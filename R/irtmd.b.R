IRTMDClass <- R6::R6Class(
  "IRTMDClass",
  inherit = IRTMDBase,
  private = jamirtMerge(jamirtSharedPrivate, list(
    .plotOverride = function(kind, model) {
      if (identical(kind, "ab") && (private$.mdBaseMD() || !is.null(private$.mdCenter())))
        return(NULL)
      if (kind %in% c("wright", "guttman", "modal") && !is.null(private$.mdCenter()))
        return(NULL)
      if (kind %in% c("test_fit_curve", "itemfit", "catfit"))
        return(NULL)
      if (!private$.mdSurfaces())
        return(private$.mdSurfaceMessage())
      switch(kind,
        occ = private$.md_items(model, "occ"),
        ccc = private$.md_items(model, "ccc"),
        icc = private$.md_items(model, "icc"),
        iic = private$.md_items(model, "info"),
        tcc = private$.md_test(model, "score"),
        tic = private$.md_test(model, "info"),
        infoloss = private$.md_infoloss(model),
        theta = private$.md_theta(model),
        ab = private$.md_ab(model),
        wright = private$.md_wright(model),
        guttman = private$.md_guttman(model),
        modal = private$.md_modal(model))
    },

    .itemNames = function() private$.mdItems(),

    .runStage = function(fit, stage) {
      if (identical(stage, "loadings"))
        tryCatch(private$.fillMdDiscDiff(fit$model), error = function(e) private$.res()$MDiscDiff$setError(paste0("The multidimensional discrimination and difficulty could not be computed: ", conditionMessage(e))))
      if (identical(stage, "tests"))
        private$.fillCorComparison(fit$model)
    },

    .postInitExtra = function() {
      try(private$.fillLatentParsFromCache(), silent = TRUE)
      tryCatch(private$.fillMdDiscDiff(), error = function(e) private$.res()$MDiscDiff$setError(paste0("The multidimensional discrimination and difficulty could not be computed: ", conditionMessage(e))))
    },

    .coefOf = function(model, ...) private$.mdCoef(model, ...),

    .coefsPrepare = function(model) private$.mdEstimated(model),

    .coefBlank = function(item, column, value) private$.mdBlank(item, column, value),

    .scoreEntries = function(entry, method, sig, model) private$.mdScoreEntries(method, sig, model),

    .scoreNotes = function() private$.mdScoreNote(),

    .thetaScoresForSave = function(model, method, rows) private$.thetaScoresMd(model, method, rows),

    .scoreColumn = function(theta, w) theta[, w$dim],

    .showCoefs = function(ready) {
      res <- private$.res()
      problem <- private$.mdProblem()
      res$Coefs$setVisible(ready || (!is.null(problem) && length(private$.mdItems()) > 0))
      res$Coefs$setNote("md", problem)
    },

    .refreshExtra = function(usable, ready, model_ok) {
      private$.res()$DimCor$setVisible(usable && private$.mdShowCor())
      private$.showCorComparison()
    },

    .declareStart = function() {
      if (isTRUE(self$options$md_discdiff))
        for (item in private$.mdItems())
          private$.res()$MDiscDiff$addRow(rowKey = item, values = list(item = item))
    },

    .declareLoadings = function(items) private$.declareDimensions(),

    .declareLatent = function() invisible(),

    .mdMax = 10L,

    .mdConfirmatory = function() identical(as.character(self$options$approach), "confirmatory"),

    .mdBoxes = function() {
      if (!private$.mdConfirmatory())
        return(integer())
      k <- seq_along(self$options$dims)
      k[vapply(k, function(j) length(private$.mdDimVars(j)) > 0, TRUE)]
    },

    .mdDimVars = function(j) {
      dims <- self$options$dims
      if (j > length(dims) || is.null(dims[[j]]$vars)) return(character())
      private$.asChr(dims[[j]]$vars)
    },

    .mdNdim = function() {
      if (private$.mdConfirmatory())
        return(length(private$.mdBoxes()))
      x <- trimws(as.character(self$options$ndim))
      n <- if (length(x) == 1 && !is.na(x) && grepl("^[0-9]+$", x)) suppressWarnings(as.integer(x)) else NA_integer_
      if (is.na(n)) 0L else n
    },

    .cmpAlt = function() private$.mdCorMatrix("cmp_cor_values"),

    .cmpBase = function() {
      D <- private$.mdNdim()
      if (private$.mdCorFixed()) private$.mdCorMatrix() else matrix(NA_real_, D, D)
    },

    .cmpGiven = function() {
      private$.mdConfirmatory() && private$.mdNdim() >= 2L && any(is.finite(private$.cmpAlt()[lower.tri(private$.cmpAlt())]))
    },

    .cmpRelation = function() {
      lower <- function(m) m[lower.tri(m)]
      b <- lower(private$.cmpBase())
      a <- lower(private$.cmpAlt())
      fb <- is.finite(b)
      fa <- is.finite(a)
      equal <- function(x, y) all(abs(x - y) < 1e-12)
      if (identical(fb, fa) && equal(b[fb], a[fa]))
        return("same")
      if (all(!fb | fa) && equal(b[fb], a[fb]))
        return("nested")
      if (all(!fa | fb) && equal(a[fa], b[fa]))
        return("nested")
      "nonnested"
    },

    .cmpProblem = function() {
      if (!private$.cmpGiven())
        return(NULL)
      if (!is.null(private$.mdProblem()))
        return(NULL)
      if (identical(private$.cmpRelation(), "same"))
        return("The alternative model is the current model.")
      m <- private$.cmpAlt()
      if (any(abs(m[is.finite(m)]) >= 1))
        return("A fixed correlation must lie between -1 and 1.")
      if (!is.null(private$.knownThetaVar()))
        return("The comparison is not available when fixed ability estimates are used.")
      if (identical(private$.cmpRelation(), "nonnested") && !requireNamespace("nonnest2", quietly = TRUE))
        return("The tests need the R package nonnest2, which is not installed.")
      NULL
    },

    .cmpSyntax = function() private$.mirtModel(cors = private$.cmpAlt()),

    .cmpFit = function() {
      type <- private$.mirtType()
      syntax <- private$.cmpSyntax()
      args <- list(private$.modelData(), model = syntax, itemtype = type, method = self$options$estimator, dentype = private$.dentype(),
                   technical = private$.technical(), pars = "values")
      table <- tryCatch(suppressWarnings(suppressMessages(do.call(mirt::mirt, args))), error = function(e) NULL)
      if (!is.null(table))
        table <- private$.latentPars(table, cors = private$.cmpAlt())
      private$.fitModel(type, pars = table, model = syntax)
    },

    .cmpKeys = function() {
      criteria <- intersect(c("aic", "bic", "sabic", "hq"), private$.asChr(self$options$cmp_comparison))
      based <- as.character(self$options$cmp_delta_based)
      if (length(based) != 1 || !based %in% c("G2", "M2", "M2star", "C2")) based <- "G2"
      c("chi_sq", if (length(criteria) > 0) paste0("delta_", criteria), paste0("delta_", c("rmsea", "cfi", "tli", if (based != "G2") "srmsr")))
    },

    .nnModel = function() private$.mirtModel(),

    .nnProblem = function() {
      type <- as.character(self$options$nn_itemtype)
      if (length(type) == 1 && !is.na(type) && grepl("^PC", type) && !private$.mdConfirmatory())
        return("The partially compensatory models need the confirmatory approach: assign the items to the dimensions.")
      if (length(type) == 1 && !is.na(type) && identical(type, "Rasch") && !private$.mdConfirmatory())
        return("The 1-parameter logistic model needs the confirmatory approach: assign the items to the dimensions.")
      private$.nnProblemUni()
    },

    .altNeedsConfirmatory = function() {
      alt <- private$.altBase()
      !is.na(alt) && !private$.mdConfirmatory() && alt %in% c("Rasch", "pcm")
    },

    .altNested = function() if (private$.altNeedsConfirmatory()) FALSE else private$.altNestedUni(),

    .altProblem = function() {
      if (private$.altNeedsConfirmatory())
        return("The 1-parameter logistic model needs the confirmatory approach: assign the items to the dimensions.")
      private$.altProblemUni()
    },

    .altType = function() {
      type <- private$.altTypeUni()
      if (!is.na(type) && private$.mdPartial() && type %in% names(private$.mdPartialTypes))
        return(unname(private$.mdPartialTypes[type]))
      type
    },

    .altModel = function() private$.mirtModel(),

    .getCorComparison = function(fitted_model) {
      holder <- private$.res()$corComparisonState
      if (!is.null(private$.stateOf(holder)))
        return(private$.stateOf(holder))
      value <- list(status = "failed", problem = "The alternative model did not converge or could not be estimated.")
      alt <- private$.cmpFit()
      converged <- !is.null(alt) && isTRUE(tryCatch(mirt::extract.mirt(alt, "converged"), error = function(e) TRUE))
      if (converged) {
        if (identical(private$.cmpRelation(), "nested")) {
          nest <- function(m) tryCatch(as.numeric(mirt::extract.mirt(m, "nest")), error = function(e) NA_real_)
          alt_first <- isTRUE(nest(alt) <= nest(fitted_model))
          anova_result <- tryCatch(if (alt_first) anova(alt, fitted_model) else anova(fitted_model, alt), error = function(e) NULL)
          if (!is.null(anova_result) && all(is.finite(c(anova_result$AIC, anova_result$BIC)))) {
            based <- as.character(self$options$cmp_delta_based)
            m2 <- NULL
            if (length(based) == 1 && based %in% c("M2", "M2star", "C2")) {
              type <- switch(based, M2 = NULL, M2star = "M2*", C2 = "C2")
              run <- function(model) tryCatch(private$.m2(model, type), error = function(e) sub("[[:space:]]+$", "", conditionMessage(e)))
              m2 <- list(current = run(fitted_model), alt = run(alt))
            }
            value <- list(status = "ok", kind = "nested", anova = anova_result, alt_first = alt_first, alt = alt, m2 = m2)
          } else {
            value$problem <- "The models could not be compared."
          }
        } else {
          current_se <- private$.seModelFor(fitted_model, private$.mirtType(), private$.fixedPars()$pars, syntax = private$.mirtModel())
          alt_se <- private$.seModelFor(alt, private$.mirtType(), syntax = private$.cmpSyntax())
          if (is.null(current_se) || is.null(alt_se)) {
            value$problem <- if (is.null(current_se) && is.null(alt_se))
              "The standard errors of the parameters, which the tests need, could not be computed for both models."
            else
              sprintf("The standard errors of the parameters of the %s model, which the tests need, could not be computed (mirt could not invert its information matrix).",
                      if (is.null(alt_se)) "alternative" else "current")
          } else {
            result <- tryCatch(suppressWarnings(suppressMessages(nonnest2::vuongtest(current_se, alt_se))), error = function(e) e)
            if (inherits(result, "error")) {
              value$problem <- sprintf("The tests could not be computed (%s).", sub("[[:space:]]+$", "", conditionMessage(result)))
            } else {
              value <- list(status = "ok", kind = "nonnested", omega = result$omega, p_omega = result$p_omega, lrt = result$LRTstat,
                            p_a = result$p_LRT$A, p_b = result$p_LRT$B, rho = private$.rhoHat(current_se, alt_se))
            }
          }
        }
      }
      holder$setState(private$.packModels(value))
      value
    },

    .fillCorComparison = function(fitted_model) {
      res <- private$.res()
      nested <- res$CorComparison
      nonnested <- res$CorNonNested
      if (!private$.cmpGiven() || !is.null(private$.cmpProblem()))
        return()
      comparison <- private$.getCorComparison(fitted_model)
      if (!identical(comparison$status, "ok"))
        return()
      set <- function(table, key, values) {
        if (!key %in% table$rowKeys) table$addRow(rowKey = key, values = values) else table$setRow(rowKey = key, values = values)
      }
      if (identical(comparison$kind, "nested")) {
        labels <- private$.compLabels
        a <- comparison$anova
        set(nested, "chi_sq", private$.tidyValues(list(Index = labels[["chi_sq"]], Value = a$X2[2], df = a$df[2], p = a$p[2])))
        sign <- if (isTRUE(comparison$alt_first)) 1 else -1
        for (index in intersect(c("aic", "bic", "sabic", "hq"), private$.asChr(self$options$cmp_comparison))) {
          key <- paste0("delta_", index)
          values <- a[[toupper(index)]]
          set(nested, key, private$.tidyValues(list(Index = labels[[key]], Value = sign * (values[1] - values[2]), df = "", p = "")))
        }
        based <- as.character(self$options$cmp_delta_based)
        if (length(based) != 1 || !based %in% c("G2", "M2", "M2star", "C2")) based <- "G2"
        problem <- NULL
        if (based == "G2") {
          current <- as.list(fitted_model@Fit)
          alt <- as.list(comparison$alt@Fit)
        } else if (is.character(comparison$m2$current) || is.character(comparison$m2$alt)) {
          problem <- sprintf("The differences could not be computed with %s (mirt: %s).", unname(private$.fitLabels[based]),
                             if (is.character(comparison$m2$current)) comparison$m2$current else comparison$m2$alt)
        } else {
          current <- as.list(comparison$m2$current)
          alt <- as.list(comparison$m2$alt)
        }
        for (key in intersect(private$.cmpKeys(), c("delta_rmsea", "delta_cfi", "delta_tli", "delta_srmsr"))) {
          index <- toupper(sub("^delta_", "", key))
          value <- if (is.null(problem)) {
            d <- suppressWarnings(as.numeric(alt[[index]]) - as.numeric(current[[index]]))
            if (length(d) == 1 && is.finite(d)) d else NA_real_
          } else NA_real_
          set(nested, key, private$.tidyValues(list(Index = labels[[key]], Value = value, df = "", p = "")))
        }
        nested$setNote("deltafail", problem)
      } else {
        set(nonnested, "omega", list(Statistic = "ω²", Value = comparison$omega, p = comparison$p_omega))
        set(nonnested, "lrt_a", list(Statistic = "LRT", Value = comparison$lrt, p = comparison$p_a))
        set(nonnested, "lrt_b", list(Statistic = "LRT", Value = comparison$lrt, p = comparison$p_b))
        set(nonnested, "rho", list(Statistic = private$.rhoLabel, Value = comparison$rho, p = NA_real_))
      }
    },

    .showCorComparison = function() {
      res <- private$.res()
      given <- private$.cmpGiven() && is.null(private$.mdProblem())
      problem <- if (given) private$.cmpProblem() else NULL
      relation <- if (given && is.null(problem)) private$.cmpRelation() else NA_character_
      state <- private$.stateOf(res$corComparisonState)
      ok <- !is.null(state) && identical(state$status, "ok")
      res$CorComparison$setVisible(given && identical(relation, "nested") && ok)
      res$CorNonNested$setVisible(given && (identical(relation, "nonnested") && ok || !is.null(problem) || (!is.null(state) && !ok)))
      res$CorNonNested$setNote("problem", if (given) { if (!is.null(problem)) problem else if (!is.null(state) && !ok) state$problem })
    },

    .saveDims = function() {
      D <- private$.mdNdim()
      if (D < 2L)
        return(integer())
      k <- seq_len(min(D, private$.mdMax))
      k[vapply(k, function(i) isTRUE(self$options[[paste0("save_dim", i)]]), TRUE)]
    },

    .mdScoreEntries = function(method, sig, model) {
      names <- private$.mdDimNames()
      lapply(private$.saveDims(), function(d) {
        list(out = "factor_scores", key = paste("factor scores", method, sig, "dimension", d, sep = " # "),
             title = paste("Factor score -", names[d]),
             description = sprintf("%s factor scores for %s: %s", method, model, names[d]),
             measure = "continuous", item = NULL, dim = d)
      })
    },

    .mdScoreNote = function() {
      if (isTRUE(self$options$factor_scores) && length(private$.saveDims()) == 0)
        "Tick the dimensions whose factor scores are to be saved (Person Analysis)."
      else
        character()
    },

    .thetaScoresMd = function(fitted_model, method, rows) {
      args <- list(fitted_model, method = if (identical(method, "WML")) "WLE" else method, full.scores = TRUE)
      rotation <- private$.mdRotation()
      if (!identical(rotation, "none"))
        args$rotate <- rotation
      if (identical(method, "EAP"))
        args <- c(args, private$.densityArgs())
      theta <- tryCatch(do.call(mirt::fscores, args), error = function(e) NULL)
      if (is.null(theta))
        return(NULL)
      theta <- as.matrix(theta)
      if (nrow(theta) != length(rows) || ncol(theta) < private$.mdNdim())
        return(NULL)
      theta[!is.finite(theta)] <- NA_real_
      theta[, seq_len(private$.mdNdim()), drop = FALSE]
    },

    .mdSurfaces = function() private$.mdNdim() >= 2L && is.null(private$.mdPlotDims()$problem),

    .mdSurfaceMessage = function() {
      problem <- private$.mdPlotDims()$problem
      private$.drawMessage("Not available", if (is.null(problem)) "The 3D plots need at least two dimensions." else problem)
      TRUE
    },

    .mdDimNames = function() {
      k <- if (private$.mdConfirmatory()) private$.mdBoxes() else seq_len(private$.mdNdim())
      names <- vapply(k, function(j) {
        x <- if (private$.mdConfirmatory() && j <= length(self$options$dims)) self$options$dims[[j]]$label else NULL
        x <- if (is.null(x) || length(x) != 1 || !private$.mdConfirmatory()) NA_character_ else trimws(as.character(x))
        if (is.na(x) || !nzchar(x)) sprintf("Dimension %d", j) else x
      }, "")
      make.unique(names, sep = " ")
    },

    .mdItems = function() {
      if (!private$.mdConfirmatory())
        return(private$.asChr(self$options$items))
      items <- unlist(lapply(private$.mdBoxes(), function(j) private$.mdDimVars(j)))
      if (is.null(items)) character() else unique(as.character(items))
    },

    .mdPattern = function() {
      items <- private$.mdItems()
      boxes <- private$.mdBoxes()
      pattern <- matrix(FALSE, nrow = length(items), ncol = length(boxes), dimnames = list(items, NULL))
      for (d in seq_along(boxes))
        pattern[match(private$.mdDimVars(boxes[d]), items), d] <- TRUE
      pattern
    },

    .mdCorMatrix = function(option = "cor_values", D = private$.mdNdim()) {
      m <- matrix(NA_real_, D, D)
      if (D < 2)
        return(m)
      start <- if (identical(option, "cor_values")) 0 else NA_real_
      m[lower.tri(m)] <- start
      for (row in self$options[[option]]) {
        ij <- suppressWarnings(as.integer(strsplit(as.character(row$key)[1], "_", fixed = TRUE)[[1]]))
        if (length(ij) != 2L || anyNA(ij) || ij[1] > D || ij[2] >= ij[1] || ij[2] < 1L)
          next
        value <- private$.parsNumber(row$value)
        m[ij[1], ij[2]] <- if (!is.null(value) && is.finite(value)) value else NA_real_
      }
      m
    },

    .mdCorFixed = function() {
      private$.mdConfirmatory() && identical(as.character(self$options$cor_mode), "fixed") && any(is.finite(private$.mdCorMatrix()))
    },

    .mdProblem = function() {
      D <- private$.mdNdim()
      J <- length(private$.mdItems())
      if (private$.mdConfirmatory()) {
        if (D < 2)
          return("Assign items to at least two dimensions.")
        pattern <- private$.mdPattern()
        if (any(colSums(pattern) < 1))
          return("Every dimension needs an item.")
        m <- private$.mdCorMatrix()
        if (identical(as.character(self$options$cor_mode), "fixed") && any(abs(m[is.finite(m)]) >= 1))
          return("A fixed correlation must lie between -1 and 1.")
      } else if (D < 2L || D > private$.mdMax) {
        return(sprintf("Enter the number of dimensions: a whole number from 2 to %d.", private$.mdMax))
      } else if (J > 0 && D >= J) {
        return("The number of dimensions must be smaller than the number of items.")
      } else if (identical(private$.mirtTypeOf(as.character(self$options$itemtype)), "Rasch") ||
                 identical(as.character(private$.variant()), "pcm")) {
        return("The 1-parameter logistic model needs the confirmatory approach: assign the items to the dimensions.")
      }
      NULL
    },

    .mdRotation = function() {
      rotation <- as.character(self$options$rotation)
      if (private$.mdConfirmatory() || length(rotation) != 1 || is.na(rotation) || !nzchar(rotation)) "none" else rotation
    },

    .mdPartial = function() {
      private$.mdConfirmatory() && identical(as.character(self$options$response_model), "partial") &&
        as.character(self$options$itemtype) %in% names(private$.mdPartialTypes)
    },

    .mdPartialTypes = c(Rasch = "PC1PL", `2PL` = "PC2PL", `3PL` = "PC3PL", graded = "PCgraded"),

    .mirtModel = function(variant = private$.variant(), cors = NULL) {
      if (!private$.mdConfirmatory())
        return(private$.mdNdim())
      items <- private$.mdItems()
      boxes <- private$.mdBoxes()
      D <- length(boxes)
      if (D < 2)
        return(1)
      lines <- character()
      for (d in seq_len(D)) {
        index <- match(private$.mdDimVars(boxes[d]), items)
        lines <- c(lines, sprintf("F%d = %s", d, paste(index, collapse = ",")))
      }
      pairs <- utils::combn(D, 2, function(x) sprintf("F%d*F%d", x[1], x[2]))
      lines <- c(lines, paste0("COV = ", paste(pairs, collapse = ", ")))
      m <- if (is.null(cors)) { if (private$.mdCorFixed()) private$.mdCorMatrix() else NULL } else cors
      if (!is.null(m) && any(is.finite(m[lower.tri(m)]))) {
        start <- character()
        fixed <- character()
        for (i in 2:D) for (j in seq_len(i - 1L)) {
          if (is.finite(m[i, j])) {
            start <- c(start, sprintf("(GROUP, COV_%d%d, %s)", i, j, format(m[i, j], scientific = FALSE)))
            fixed <- c(fixed, sprintf("(GROUP, COV_%d%d)", i, j))
          }
        }
        lines <- c(lines, paste0("START = ", paste(start, collapse = ", ")), paste0("FIXED = ", paste(fixed, collapse = ", ")))
      }
      paste(lines, collapse = "\n")
    },

    .itemsReady = function() {
      length(private$.mdItems()) >= 2 && private$.mdNdim() >= 2 && is.null(private$.mdProblem())
    },

    .mirtTypeOf = function(type) {
      if (private$.mdPartial() && type %in% names(private$.mdPartialTypes))
        return(unname(private$.mdPartialTypes[type]))
      switch(type, pcm = "Rasch", gum = "ggum", type)
    },

    .slopeIntercept = function() !(private$.type() %in% private$.oneForm),

    .useIRTpars = function() FALSE,

    .genDifficultyWanted = function() FALSE,

    .idealLocationWanted = function() FALSE,

    .nested = function() FALSE,

    .logisticColumns = function(itemtype, slope) {
      D <- private$.mdNdim()
      slopes <- paste0("a", seq_len(D))
      intercept <- if (private$.mdPartial()) paste0("d", seq_len(D)) else "d"
      raw <- switch(itemtype,
        Rasch  = intercept,
        `2PL`  = c(slopes, intercept),
        `3PL`  = c(slopes, intercept, "g"),
        `3PLu` = c(slopes, intercept, "u"),
        `4PL`  = c(slopes, intercept, "g", "u"))
      shown <- ifelse(raw %in% c("g", "u"), raw, raw)
      list(raw = raw, shown = unname(shown))
    },

    .coefTitles = function(itemtype, titles, slope = FALSE) {
      raw <- names(titles)
      out <- private$.coefTitlesUni(itemtype, titles, slope)
      symbol <- if (itemtype %in% c("ideal", "ggum")) "α" else "a"
      for (j in seq_along(raw)) {
        r <- raw[j]
        if (grepl("^a[0-9]+$", r)) {
          out[j] <- sprintf("%s<sub>%s</sub>", symbol, sub("^a", "", r))
        } else if (grepl("^log\\.d[0-9]+_[0-9]+$", r)) {
          out[j] <- sprintf("ln d<sub>%s<sub>%s</sub></sub>", sub("^log\\.d([0-9]+)_([0-9]+)$", "\\1", r),
                            sub("^log\\.d([0-9]+)_([0-9]+)$", "\\2", r))
        } else if (grepl("^d[0-9]+_[0-9]+$", r)) {
          out[j] <- sprintf("d<sub>%s<sub>%s</sub></sub>", sub("^d([0-9]+)_([0-9]+)$", "\\1", r), sub("^d([0-9]+)_([0-9]+)$", "\\2", r))
        } else if (private$.mdPartial() && itemtype %in% c("Rasch", "2PL", "3PL", "3PLu", "4PL") && grepl("^d[0-9]+$", r)) {
          out[j] <- sprintf("d<sub>%s</sub>", sub("^d", "", r))
        }
      }
      out
    },

    .mdCoef = function(model, ...) {
      rotation <- private$.mdRotation()
      result <- NULL
      invisible(utils::capture.output(result <- if (identical(rotation, "none")) mirt::coef(model, ...)
                                      else mirt::coef(model, rotate = rotation, ...)))
      result
    },

    .mdBlank = function(item, column, value) {
      est <- private$.mdEst[[item]]
      val <- private$.mdVal[[item]]
      if (is.null(est))
        return(FALSE)
      if (grepl("_[0-9]+$", column)) {
        slope <- paste0("a", sub("^.*_([0-9]+)$", "\\1", column))
        return(slope %in% names(est) && !isTRUE(est[[slope]]) && isTRUE(abs(val[[slope]]) < 1e-12))
      }
      if (!grepl("^a[0-9]+$", column) && !(private$.mdPartial() && grepl("^d[0-9]+$", column)))
        return(FALSE)
      if (is.na(value) || abs(value) > 1e-12)
        return(FALSE)
      column %in% names(est) && !isTRUE(est[[column]])
    },

    .mdEst = list(),

    .mdVal = list(),

    .mdEstimated = function(model) {
      values <- tryCatch(mirt::mod2values(model), error = function(e) NULL)
      private$.mdEst <- list()
      private$.mdVal <- list()
      if (is.null(values))
        return(invisible())
      values <- values[values$item != "GROUP", , drop = FALSE]
      for (item in unique(values$item)) {
        v <- values[values$item == item, , drop = FALSE]
        private$.mdEst[[item]] <- stats::setNames(as.logical(v$est), v$name)
        private$.mdVal[[item]] <- stats::setNames(as.numeric(v$value), v$name)
      }
      invisible()
    },

    .latentPars = function(pars = NULL, cors = NULL) {
      hold <- !private$.latentFree() && (private$.latentForced() || private$.latentShifted())
      if (!hold)
        return(pars)
      values <- private$.latentValues()
      table <- if (is.null(pars)) private$.latentDefaults() else pars
      if (is.null(table))
        return(pars)
      group <- table$item == "GROUP"
      D <- private$.mdNdim()
      for (k in seq_len(D)) {
        for (name in c(sprintf("MEAN_%d", k), sprintf("COV_%d%d", k, k))) {
          index <- group & table$name == name
          table$est[index]   <- FALSE
          table$value[index] <- if (grepl("^MEAN", name)) values[["mean"]] else values[["var"]]
        }
      }
      table
    },

    .noconvHint = function() paste0(" With several dimensions, a model that does not converge often means that the data do not support that many ",
                                    "dimensions (the dimensions are almost perfectly correlated, as with unidimensional data): try fewer dimensions."),

    .fitErrorText = function() {
      text <- private$.fitErrorTextUni()
      problem <- private$.lastFitError
      if (is.character(problem) && length(problem) == 1 && grepl("singular|negative eigenvalue|not positive", problem, ignore.case = TRUE))
        text <- paste0(text, " This happens when two dimensions are (almost) perfectly correlated, as when the data are unidimensional: use fewer dimensions or change the convergence tolerance.")
      text
    },

    .fillLatentPars = function(fitted_model) {
      if (!private$.latentWanted())
        return()
      table <- private$.res()$LatentPars
      D <- private$.mdNdim()
      if (!private$.needsValue(table, "dim1", "mean"))
        return()
      values <- tryCatch(mirt::mod2values(fitted_model), error = function(e) NULL)
      if (is.null(values))
        return()
      group <- values$item == "GROUP"
      get   <- function(name, column) {
        v <- values[[column]][group & values$name == name]
        if (length(v) == 0) NA else v[1]
      }
      names <- private$.mdDimNames()
      for (k in seq_len(D))
        table$setRow(rowKey = paste0("dim", k), values = private$.tidyValues(
          list(dim = names[k], mean = get(sprintf("MEAN_%d", k), "value"), var = get(sprintf("COV_%d%d", k, k), "value"))))
      fixed_mean <- !vapply(seq_len(D), function(k) isTRUE(get(sprintf("MEAN_%d", k), "est")), TRUE)
      fixed_var  <- !vapply(seq_len(D), function(k) isTRUE(get(sprintf("COV_%d%d", k, k), "est")), TRUE)
      notes <- c(if (any(fixed_mean)) "a mean that is not estimated is fixed at 0",
                 if (any(fixed_var)) "a variance that is not estimated is fixed at 1")
    },

    .fillLatentParsFromCache = function() {
      state <- private$.stateOf(private$.res()$modelState)
      if (private$.itemsReady() && !is.null(state) && identical(state$status, "ok"))
        private$.fillLatentPars(state$model)
    },

    .mdSummary = function(fitted_model) {
      rotation <- private$.mdRotation()
      result <- NULL
      invisible(utils::capture.output(result <- tryCatch(
        suppressWarnings(mirt::summary(fitted_model, rotate = rotation, verbose = FALSE)), error = function(e) NULL)))
      result
    },

    .fillMdDiscDiff = function(model = NULL) {
      table <- private$.res()$MDiscDiff
      if (is.null(table) || !isTRUE(self$options$md_discdiff) || isTRUE(private$.stateOf(table)$filled)) return(invisible())
      if (is.null(model)) {
        state <- private$.stateOf(private$.res()$modelState)
        if (!private$.itemsReady() || is.null(state) || !identical(state$status, "ok")) return(invisible())
        model <- state$model
      }
      items <- colnames(model@Data$data)
      a <- tryCatch(as.numeric(mirt::MDISC(model)), error = function(e) NULL)
      d <- tryCatch(as.matrix(mirt::MDIFF(model)), error = function(e) NULL)
      if (is.null(a) || length(a) != length(items)) {
        table$setNote("md", "The multidimensional discrimination and difficulty are not available for the selected model.")
        return(invisible())
      }
      if (!is.null(d) && nrow(d) != length(items)) d <- NULL
      K <- if (is.null(d)) 0L else ncol(d)
      for (k in seq_len(K))
        table$addColumn(name = paste0("d", k), title = if (K == 1) "d<sup>MD</sup>" else sprintf("d<sup>MD</sup><sub>%d</sub>", k),
                        type = "number", format = "zto")
      for (i in seq_along(items)) {
        row <- list(item = items[i], a = a[i])
        for (k in seq_len(K)) row[[paste0("d", k)]] <- if (is.finite(d[i, k])) d[i, k] else ""
        if (items[i] %in% table$rowKeys)
          table$setRow(rowKey = items[i], values = private$.tidyValues(row))
        else
          table$addRow(rowKey = items[i], values = private$.tidyValues(row))
      }
      table$setState(list(filled = TRUE))
      table$setNote("md", if (is.null(d)) "mirt computes the multidimensional difficulty for dichotomous and graded items only." else NULL)
      invisible()
    },

    .fillLoadings = function(fitted_model) {
      table <- private$.res()$Loadings
      items <- private$.mdItems()
      D <- private$.mdNdim()
      if (!isTRUE(self$options$std_loadings) || isTRUE(private$.stateOf(table)$failed) || length(items) == 0) {
        if (D >= 2L && private$.mdShowCor() && private$.needsValue(private$.res()$DimCor, "dim2", "c1"))
          private$.fillDimCor(fitted_model)
        return()
      }
      if (!private$.needsValue(table, items[1], "l1"))
        return()
      s <- private$.mdSummary(fitted_model)
      F <- if (is.null(s)) NULL else s$rotF
      if (is.null(F) || nrow(F) != length(items) || ncol(F) != D || any(!is.finite(F))) {
        table$setState(list(failed = TRUE))
        private$.refreshDisplay()
        return()
      }
      h2 <- if (!is.null(s$h2)) as.numeric(s$h2) else rowSums(F^2)
      for (i in seq_along(items)) {
        row <- list(item = items[i])
        if (isTRUE(self$options$std_comm))
          row$h2 <- h2[i]
        for (k in seq_len(D))
          row[[paste0("l", k)]] <- F[i, k]
        table$setRow(rowKey = items[i], values = private$.tidyValues(row))
      }
      if (isTRUE(self$options$std_eigen)) {
        eigen <- colSums(F^2)
        total <- list(item = "Total", h2 = sum(h2))
        for (k in seq_len(D))
          total[[paste0("l", k)]] <- eigen[k]
        table$setRow(rowKey = "total", values = private$.tidyValues(total))
        table$setRow(rowKey = "percent", values = list(item = "",
                     h2 = sprintf("(%s%%)", format(round(100 * sum(h2) / length(items), 1), nsmall = 1))))
      }
      private$.fillDimCor(fitted_model, s)
    },

    .mdShowCor = function() {
      if (private$.mdConfirmatory() && identical(as.character(self$options$cor_mode), "fixed")) {
        R <- tryCatch(private$.mdCorMatrix(), error = function(e) NULL)
        off <- if (is.null(R)) NULL else R[lower.tri(R)]
        if (length(off) && all(is.finite(off)) && all(off == 0))
          return(FALSE)
      }
      private$.mdConfirmatory() || private$.mdRotation() %in% c("oblimin", "promax", "quartimin", "simplimax")
    },

    .fillDimCor = function(fitted_model, s = private$.mdSummary(fitted_model)) {
      table <- private$.res()$DimCor
      D <- private$.mdNdim()
      names <- private$.mdDimNames()
      R <- if (is.null(s)) NULL else s$fcor
      if (is.null(R) || nrow(R) != D) {
        cov <- tryCatch(mirt::coef(fitted_model, simplify = TRUE)$cov, error = function(e) NULL)
        R <- if (is.null(cov) || nrow(cov) != D) NULL else stats::cov2cor(cov)
      }
      if (is.null(R))
        return()
      for (i in seq_len(D)) {
        row <- list(dim = names[i])
        for (j in seq_len(D))
          row[[paste0("c", j)]] <- if (j < i) R[i, j] else if (j == i) "—" else ""
        table$setRow(rowKey = paste0("dim", i), values = private$.tidyValues(row))
      }
      table$setNote("cor", NULL)
    },

    .declareDimensions = function() {
      res <- private$.res()
      D <- private$.mdNdim()
      names <- private$.mdDimNames()
      items <- private$.mdItems()

      loadings <- res$Loadings
      for (k in seq_len(D))
        loadings$addColumn(name = paste0("l", k), title = names[k], type = "number", format = "zto")
      loadings$addColumn(name = "h2", title = "h<sup>2</sup>", type = "number", format = "zto", visible = "(std_comm || std_eigen)")
      for (item in items)
        loadings$addRow(rowKey = item, values = list(item = item))
      if (isTRUE(self$options$std_eigen)) {
        loadings$addRow(rowKey = "total", values = list(item = "Total"))
        loadings$addRow(rowKey = "percent", values = list(item = ""))
      }

      cor <- res$DimCor
      for (k in seq_len(D))
        cor$addColumn(name = paste0("c", k), title = names[k], type = "number", format = "zto")
      for (k in seq_len(D))
        cor$addRow(rowKey = paste0("dim", k), values = list(dim = names[k]))

      latent <- res$LatentPars
      for (k in seq_len(D))
        latent$addRow(rowKey = paste0("dim", k), values = list(dim = names[k]))
    },

    .mdAngles = function() {
      angle <- function(x, default) {
        x <- suppressWarnings(as.numeric(x))
        if (length(x) != 1 || !is.finite(x)) default else x
      }
      az <- angle(self$options$view_az, -37.5); el <- max(-90, min(90, angle(self$options$view_el, 30)))
      list(roll = el - 90, pitch = 0, yaw = az, azimuth = az, elevation = el)
    },

    .mdCube = function() {
      a <- private$.mdAngles()
      rad <- a$azimuth * pi / 180
      sx <- sin(rad); cy <- cos(rad)
      xNear <- if (sx < 0) "xmin" else "xmax"; yNear <- if (cy > 0) "ymin" else "ymax"
      xFar <- setdiff(c("xmin", "xmax"), xNear); yFar <- setdiff(c("ymin", "ymax"), yNear)
      xLeft <- if (cy > 1e-9) "xmin" else if (cy < -1e-9) "xmax" else xNear
      yLeft <- if (sx > 1e-9) "ymin" else if (sx < -1e-9) "ymax" else yNear
      lab <- if (a$elevation > 0) list(x = c("zmin", yNear), y = c("zmin", xNear)) else list(x = "auto", y = "auto")
      lab$z <- if (xLeft == xFar) c(xLeft, yLeft) else if (yLeft == yFar) c(yLeft, xLeft) else "auto"
      ggcube::coord_3d(roll = a$roll, pitch = a$pitch, yaw = a$yaw, light = "none", scale_depth = FALSE,
                       xlabels = lab$x, ylabels = lab$y, zlabels = lab$z)
    },

    .mdPlotDims = function() {
      D <- private$.mdNdim()
      if (D <= 2L) return(list(axes = 1:2, fixed = numeric(0), vary = integer(0), values = numeric(0), D = 2L))
      opt <- function(n) tryCatch(self$options[[n]], error = function(e) NULL)
      ks <- seq_len(D)
      rows <- self$options$pd_dims
      role <- function(k) {
        r <- if (k <= length(rows)) rows[[k]]$role else NULL
        if (is.null(r) || length(r) != 1L) (if (k <= 2L) "axis" else "fixed") else as.character(r)
      }
      axes <- ks[vapply(ks, function(k) identical(role(k), "axis"), TRUE)]
      if (length(axes) != 2L)
        return(list(problem = "Choose two dimensions as plot axes in \"Dimensions to plot\" (Characteristic Surfaces)."))
      vary <- setdiff(ks[vapply(ks, function(k) identical(role(k), "vary"), TRUE)], axes)
      rest <- setdiff(ks, c(axes, vary))
      fixed <- vapply(rest, function(k) {
        v <- if (k <= length(rows)) suppressWarnings(as.numeric(rows[[k]]$value)) else 0
        if (length(v) == 1 && is.finite(v)) v else 0
      }, 0)
      names(fixed) <- rest
      values <- suppressWarnings(as.numeric(unlist(opt("pd_values"))))
      values <- unique(values[is.finite(values)])
      if (length(vary) && !length(values))
        return(list(problem = "Add the values of the varied dimensions."))
      list(axes = axes, fixed = fixed, vary = vary, values = values, D = D)
    },

    .mdAxisLabels = function(z) {
      a <- private$.mdPlotDims()$axes
      ggplot2::labs(x = bquote(theta[.(a[1])]), y = bquote(theta[.(a[2])]), z = z)
    },

    .mdGrid = function(range, n = 41L) {
      pd <- private$.mdPlotDims()
      r1 <- private$.plotRangeDim(pd$axes[1], draw = FALSE); r2 <- private$.plotRangeDim(pd$axes[2], draw = FALSE)
      if (is.null(r1)) r1 <- range
      if (is.null(r2)) r2 <- range
      g <- expand.grid(t1 = seq(r1[1], r1[2], length.out = n), t2 = seq(r2[1], r2[2], length.out = n))
      if (length(pd$vary)) {
        n_base <- nrow(g)
        combos <- expand.grid(rep(list(pd$values), length(pd$vary)))
        g <- g[rep(seq_len(n_base), nrow(combos)), , drop = FALSE]
        combos <- combos[rep(seq_len(nrow(combos)), each = n_base), , drop = FALSE]
      }
      D <- max(pd$D, private$.mdNdim())
      Theta <- matrix(0, nrow(g), D)
      Theta[, pd$axes[1]] <- g$t1
      Theta[, pd$axes[2]] <- g$t2
      for (k in names(pd$fixed)) Theta[, as.integer(k)] <- pd$fixed[[k]]
      facets <- character()
      for (j in seq_along(pd$vary)) {
        k <- pd$vary[j]
        Theta[, k] <- combos[[j]]
        name <- paste0("v", k)
        levels <- sprintf("theta[%d] == %s", k, format(pd$values, trim = TRUE))
        g[[name]] <- factor(sprintf("theta[%d] == %s", k, format(combos[[j]], trim = TRUE)), levels = levels)
        facets <- c(facets, name)
      }
      rownames(g) <- NULL
      list(df = g, Theta = Theta, facets = facets)
    },

    .mdFacet = function(vars, ncol = 2L) {
      if (!length(vars)) return(NULL)
      if (length(vars) == 1L)
        return(ggplot2::facet_wrap(ggplot2::vars(!!rlang::sym(vars)), ncol = ncol, labeller = ggplot2::label_parsed))
      ggplot2::facet_grid(rows = ggplot2::vars(!!rlang::sym(vars[1])), cols = ggplot2::vars(!!!rlang::syms(vars[-1])),
                          labeller = ggplot2::label_parsed)
    },

    .mdQuoted = function(x) paste0('"', gsub('"', "'", as.character(x)), '"'),

    .mdDegrees = function() {
      pd <- private$.mdPlotDims()
      deg <- rep(90, max(pd$D, private$.mdNdim()))
      deg[pd$axes] <- 45
      deg
    },

    .mdNeeds = function() {
      if (!private$.needPackages(c("ggplot2", "ggcube"))) return(FALSE)
      TRUE
    },

    .mdSurfaceLayer = function(d, z, fill = NULL, fixed = NULL, alpha = 1) {
      aes <- ggplot2::aes(x = t1, y = t2, z = .data[[z]], group = surface)
      if (!is.null(fill)) {
        aes$fill <- ggplot2::aes(fill = .data[[fill]])$fill
        aes$colour <- ggplot2::aes(colour = .data[[fill]])$colour
      }
      do.call(ggcube::geom_surface_3d, c(list(data = d, mapping = aes, alpha = alpha, linewidth = 0.2, light = "none", inherit.aes = FALSE),
                                         if (is.null(fill)) list(fill = fixed, colour = private$.mdGridColour(fixed)) else list()))
    },

    .mdGridColour = function(col) {
      if (!length(col)) return(character(0))
      lab <- grDevices::convertColor(t(grDevices::col2rgb(col)) / 255, from = "sRGB", to = "Lab")
      L <- lab[, 1]
      L2 <- ifelse(L >= 50, pmax(L - 20, 0), pmin(L + 20, 100))
      rgb <- grDevices::convertColor(cbind(L2, lab[, 2] * 0.85, lab[, 3] * 0.85), from = "Lab", to = "sRGB")
      out <- grDevices::rgb(pmin(pmax(rgb, 0), 1))
      names(out) <- names(col)
      out
    },

    .mdColourScale = function(values) ggplot2::scale_colour_manual(values = private$.mdGridColour(values), guide = "none"),

    .mdDraw = function(p, legend = FALSE) {
      p <- p + private$.mdCube() + private$.ggTheme(legend = legend) + private$.mdCubeTheme()
      private$.ggDraw(p)
    },

    .mdCubeTheme = function() {
      ggplot2::theme(axis.line = ggplot2::element_blank(),
                     panel.background = ggplot2::element_rect(fill = "white", colour = NA),
                     panel.border = ggplot2::element_blank(),
                     plot.margin = ggplot2::margin(24, 24, 24, 24),
                     panel.grid = ggplot2::element_blank(),
                     axis.ticks = ggplot2::element_line(colour = "black", linewidth = 0.4),
                     axis.text = ggplot2::element_text(size = 16, colour = "black"),
                     axis.title = ggplot2::element_text(size = 16, colour = "black"))
    },

    .mdItemData = function(model, index, range, what) {
      grid <- private$.mdGrid(range)
      names <- colnames(model@Data$data)
      mins <- model@Data$mins
      poly <- private$.polytomousType()
      cumulative <- private$.type() %in% private$.occCumulative
      rows <- list()
      for (i in index) {
        it <- mirt::extract.item(model, i)
        P <- mirt::probtrace(it, grid$Theta)
        K <- ncol(P)
        add <- function(y, category = NA, rank = NA)
          rows[[length(rows) + 1L]] <<- data.frame(grid$df, item = names[i], category = category, rank = rank, y = as.numeric(y),
                                                   stringsAsFactors = FALSE)
        if (identical(what, "icc")) {
          add(if (poly) mirt::expected.item(it, grid$Theta, min = mins[i]) else P[, K])
        } else if (identical(what, "ccc")) {
          for (k in seq_len(K)) add(P[, k], as.character(mins[i] + k - 1L), k)
        } else if (identical(what, "occ")) {
          if (K < 2) next
          for (k in 2:K) {
            value <- mins[i] + k - 1L
            if (cumulative) add(rowSums(P[, k:K, drop = FALSE]), if (k < K) sprintf("%d or above", value) else as.character(value), k)
            else add(P[, k] / (P[, k - 1L] + P[, k]), sprintf("%d rather than %d", value, value - 1L), k)
          }
        } else {
          add(mirt::iteminfo(it, grid$Theta, degrees = private$.mdDegrees()))
        }
      }
      d <- do.call(rbind, rows)
      d$item <- factor(d$item, levels = unique(names[index]))
      if (any(!is.na(d$category))) {
        first <- !duplicated(d$category)
        d$category <- factor(d$category, levels = d$category[first][order(d$rank[first])])
      }
      d$surface <- paste(d$item, d$category)
      attr(d, "facets") <- grid$facets
      d
    },

    .md_items = function(model, what) {
      if (!is.null(private$.mdCenter())) return(private$.md2D(model, what))
      if (!private$.mdNeeds()) return(TRUE)
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      index <- private$.plotIndices()
      d <- tryCatch(private$.mdItemData(model, index, range, what), error = function(e) NULL)
      if (is.null(d) || !nrow(d)) {
        private$.drawMessage("Not available", "The surfaces could not be computed for the selected model and items.")
        return(TRUE)
      }
      facet_items <- length(index) > 1L && private$.facetItems()
      cats <- what %in% c("ccc", "occ")
      facet_cats <- cats && isTRUE(self$options$facet_cats)
      several <- length(index) > 1L && !facet_items
      colour <- private$.ggColour(if (identical(what, "info")) "info" else "curve")
      p <- ggplot2::ggplot()
      legend <- FALSE
      if (cats) {
        values <- if (identical(what, "occ")) {
          ranks <- tapply(d$rank, d$category, function(x) x[1])
          stats::setNames(private$.ggPalette(max(ranks))[ranks], levels(d$category))
        } else private$.ggPalette(nlevels(d$category))
        by <- if (several && !facet_cats) "item" else "category"
        if (identical(by, "item")) values <- private$.ggPalette(length(index))
        p <- p + private$.mdSurfaceLayer(d, "y", fill = by, alpha = 0.85) +
          ggplot2::scale_fill_manual(name = if (identical(by, "item")) "Item" else if (identical(what, "occ")) "Categories" else "Answer category",
                                     values = values) + private$.mdColourScale(values)
        legend <- TRUE
      } else if (several) {
        p <- p + private$.mdSurfaceLayer(d, "y", fill = "item", alpha = 0.85) +
          ggplot2::scale_fill_manual(name = "Item", values = private$.ggPalette(length(index))) +
          private$.mdColourScale(private$.ggPalette(length(index)))
        legend <- TRUE
      } else {
        p <- p + private$.mdSurfaceLayer(d, "y", fixed = colour)
      }
      vars <- c(if (facet_items) "item_f", if (facet_cats) "category_f", attr(d, "facets"))
      if (length(vars)) {
        p$layers[[1]]$data$item_f <- factor(private$.mdQuoted(p$layers[[1]]$data$item), levels = private$.mdQuoted(levels(d$item)))
        if (facet_cats)
          p$layers[[1]]$data$category_f <- factor(private$.mdQuoted(paste("Category", p$layers[[1]]$data$category)),
                                                  levels = private$.mdQuoted(paste("Category", levels(d$category))))
        p <- p + private$.mdFacet(vars, ncol = if (facet_items && length(vars) == 1L) min(2L, length(index)) else 2L)
      }
      zlab <- switch(what, icc = if (private$.polytomousType()) private$.ggLabels$score else private$.ggLabels$prob,
                     ccc = private$.ggLabels$prob, occ = private$.ggLabels$prob, info = private$.ggLabels$info)
      if (length(index) == 1L) p <- p + private$.ggItemName(colnames(model@Data$data)[index])
      if (what %in% c("ccc", "occ") || (identical(what, "icc") && !private$.polytomousType()))
        p <- p + ggcube::scale_z_continuous(limits = c(0, 1))
      else if (identical(what, "icc"))
        p <- p + ggcube::scale_z_continuous(limits = private$.scoreLimits(model, index))
      private$.mdDraw(p + private$.mdAxisLabels(zlab), legend = legend)
    },

    .md_test = function(model, what) {
      if (!is.null(private$.mdCenter())) return(private$.md2D(model, if (identical(what, "info")) "testinfo" else "score"))
      if (!private$.mdNeeds()) return(TRUE)
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      grid <- private$.mdGrid(range)
      d <- grid$df
      d$surface <- "test"
      facet <- private$.mdFacet(grid$facets)
      if (identical(what, "score")) {
        d$y <- as.numeric(mirt::expected.test(model, grid$Theta))
        return(private$.mdDraw(ggplot2::ggplot() + private$.mdSurfaceLayer(d, "y", fixed = private$.ggColour("curve")) + facet +
                                 ggcube::scale_z_continuous(limits = private$.scoreLimits(model)) +
                                 private$.mdAxisLabels(private$.ggLabels$score)))
      }
      d$y <- as.numeric(mirt::testinfo(model, grid$Theta, degrees = private$.mdDegrees()))
      info <- ggplot2::ggplot() + private$.mdSurfaceLayer(d, "y", fixed = private$.ggColour("info")) + facet +
        private$.mdAxisLabels(private$.ggLabels$test_info)
      private$.mdDraw(info)
    },

    .md_infoloss = function(model) {
      if (!is.null(private$.mdCenter()) && length(private$.chosenIndices(self$options$loss_items))) return(private$.md2D(model, "loss"))
      if (!private$.mdNeeds()) return(TRUE)
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      remove <- private$.chosenIndices(self$options$loss_items)
      keep <- setdiff(seq_len(ncol(model@Data$data)), remove)
      problem <- if (length(remove) == 0) "Select the items to remove in \"Items to remove\"."
                 else if (length(keep) == 0) "At least one item must remain. Remove fewer items." else NULL
      if (!is.null(problem)) {
        private$.drawMessage("Error", problem)
        return(TRUE)
      }
      grid <- private$.mdGrid(range)
      d <- grid$df
      d$surface <- "loss"
      d$y <- as.numeric(mirt::testinfo(model, grid$Theta, degrees = private$.mdDegrees(), which.items = keep) -
                          mirt::testinfo(model, grid$Theta, degrees = private$.mdDegrees()))
      private$.mdDraw(ggplot2::ggplot() + private$.mdSurfaceLayer(d, "y", fixed = private$.ggColour("info")) +
                        private$.mdFacet(grid$facets) + private$.mdAxisLabels(private$.ggLabels$loss))
    },

    .md_ab = function(model) {
      if (!private$.mdNeeds()) return(TRUE)
      a <- tryCatch(mirt::coef(model, simplify = TRUE)$items, error = function(e) NULL)
      b <- tryCatch(as.numeric(mirt::MDIFF(private$.plotModelUni())[, 1]), error = function(e) NULL)
      ax <- private$.mdPlotDims()$axes
      cols <- paste0("a", ax)
      if (is.null(a) || is.null(b) || !all(cols %in% colnames(a))) {
        private$.drawMessage("Not available", "The discriminations and the difficulties of the items could not be computed.")
        return(TRUE)
      }
      d <- data.frame(a1 = a[, cols[1]], a2 = a[, cols[2]], b = b, item = rownames(a))
      d <- d[is.finite(d$a1) & is.finite(d$a2) & is.finite(d$b), , drop = FALSE]
      p <- ggplot2::ggplot(d, ggplot2::aes(x = a1, y = a2, z = b)) +
        ggcube::geom_point_3d(colour = "black", size = 2) +
        ggcube::geom_text_3d(ggplot2::aes(label = item), size = 11 / ggplot2::.pt, colour = "black",
                             nudge_z = 0.04 * diff(range(d$b))) +
        ggplot2::labs(x = bquote(italic(a)[.(ax[1])]), y = bquote(italic(a)[.(ax[2])]), z = quote(italic(b)))
      private$.mdDraw(p)
    },

    .mdPersons = function(model) {
      method <- private$.factorScoreMethod()
      theta <- tryCatch(as.matrix(do.call(mirt::fscores, list(model, method = if (identical(method, "WML")) "WLE" else method))),
                        error = function(e) NULL)
      ax <- private$.mdPlotDims()$axes
      if (is.null(theta) || ncol(theta) < max(ax)) return(NULL)
      theta <- theta[is.finite(theta[, ax[1]]) & is.finite(theta[, ax[2]]), ax, drop = FALSE]
      if (nrow(theta) < 3) NULL else data.frame(t1 = theta[, 1], t2 = theta[, 2])
    },

    .mdDensity = function(persons, range, n = 41L) {
      h <- c(MASS::bandwidth.nrd(persons$t1), MASS::bandwidth.nrd(persons$t2))
      h[!is.finite(h) | h <= 0] <- 1
      ax <- private$.mdPlotDims()$axes
      r1 <- private$.plotRangeDim(ax[1], draw = FALSE); r2 <- private$.plotRangeDim(ax[2], draw = FALSE)
      if (is.null(r1)) r1 <- range
      if (is.null(r2)) r2 <- range
      k <- MASS::kde2d(persons$t1, persons$t2, h = h * 1.2, n = n, lims = c(r1, r2))
      d <- expand.grid(t1 = k$x, t2 = k$y)
      d$y <- as.numeric(k$z)
      d$surface <- "persons"
      d
    },

    .md_theta = function(model) {
      if (!is.null(private$.mdCenter())) return(private$.md2D(model, "theta"))
      if (!private$.mdNeeds()) return(TRUE)
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      persons <- private$.mdPersons(model)
      if (is.null(persons)) {
        private$.drawMessage("Not available", "There are not enough finite estimates of the latent traits.")
        return(TRUE)
      }
      d <- private$.mdDensity(persons, range)
      private$.mdDraw(ggplot2::ggplot() + private$.mdSurfaceLayer(d, "y", fixed = private$.ggColour("curve"), alpha = 0.6) +
                        private$.mdAxisLabels("Probability density"))
    },

    .md_wright = function(model) {
      if (!private$.mdNeeds()) return(TRUE)
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      persons <- private$.mdPersons(model)
      cf <- tryCatch(mirt::coef(model, simplify = TRUE)$items, error = function(e) NULL)
      if (is.null(persons) || is.null(cf)) {
        private$.drawMessage("Not available", "The item-person map could not be drawn for the selected model and data.")
        return(TRUE)
      }
      ax <- private$.mdPlotDims()$axes
      items <- rownames(cf)
      dcols <- grep("^d[0-9]*$", colnames(cf))
      dm <- if (length(dcols)) rowMeans(cf[, dcols, drop = FALSE], na.rm = TRUE) else rep(NA_real_, nrow(cf))
      loads <- if (private$.mdConfirmatory()) {
        P <- private$.mdPattern(); P[match(items, rownames(P)), , drop = FALSE]
      } else {
        s <- private$.mdSummary(private$.plotModelUni()); L <- if (is.null(s)) cf[, grep("^a[0-9]+$", colnames(cf)), drop = FALSE] else s$rotF
        M <- matrix(FALSE, nrow(L), ncol(L)); M[cbind(seq_len(nrow(L)), max.col(abs(L), ties.method = "first"))] <- TRUE; M
      }
      R <- list(private$.plotRangeDim(ax[1], draw = FALSE), private$.plotRangeDim(ax[2], draw = FALSE))
      R <- lapply(R, function(r) if (is.null(r)) range else r)
      span <- max(diff(R[[1]]), diff(R[[2]])); gap <- 0.08 * span; total <- 0.55 * span
      strip <- function(k) {
        rk <- R[[match(k, ax)]]; ro <- R[[3 - match(k, ax)]]
        on <- which(loads[, k] & abs(cf[, paste0("a", k)]) > 1e-6)
        if (!length(on)) return(NULL)
        b <- -dm[on] / cf[on, paste0("a", k)]
        step <- total / length(on)
        data.frame(item = items[on], b = pmin(pmax(b, rk[1]), rk[2]), pos = ro[2] + gap + (seq_along(on) - 0.5) * step, lo = rk[1], hi = rk[2])
      }
      s1 <- strip(ax[1]); s2 <- strip(ax[2])
      d <- private$.mdDensity(persons, range)
      p <- ggplot2::ggplot() + private$.mdSurfaceLayer(d, "y", fixed = private$.ggColour("curve"), alpha = 0.6)
      lines <- list(); pts <- list(); labs <- list()
      if (!is.null(s1)) {
        lines[[1]] <- data.frame(x = s1$lo, y = s1$pos, z = 0, xend = s1$hi, yend = s1$pos, zend = 0)
        pts[[1]] <- data.frame(x = s1$b, y = s1$pos, z = 0)
        labs[[1]] <- data.frame(x = s1$lo - 0.04 * span, y = s1$pos, z = 0, label = s1$item)
      }
      if (!is.null(s2)) {
        lines[[2]] <- data.frame(x = s2$pos, y = s2$lo, z = 0, xend = s2$pos, yend = s2$hi, zend = 0)
        pts[[2]] <- data.frame(x = s2$pos, y = s2$b, z = 0)
        labs[[2]] <- data.frame(x = s2$pos, y = s2$lo - 0.04 * span, z = 0, label = s2$item)
      }
      if (length(lines)) {
        ln <- do.call(rbind, lines); pt <- do.call(rbind, pts); lb <- do.call(rbind, labs)
        p <- p +
          ggcube::geom_segment_3d(data = ln, ggplot2::aes(x = x, y = y, z = z, xend = xend, yend = yend, zend = zend), colour = "grey70",
                                  linewidth = 0.3, inherit.aes = FALSE) +
          ggcube::geom_point_3d(data = pt, ggplot2::aes(x = x, y = y, z = z), colour = "black", size = 2, inherit.aes = FALSE) +
          ggcube::geom_text_3d(data = lb, ggplot2::aes(x = x, y = y, z = z, label = label), size = 11 / ggplot2::.pt, colour = "black",
                               inherit.aes = FALSE)
      }
      br <- lapply(R, function(r) { b <- pretty(r); b[b >= r[1] & b <= r[2]] })
      p <- p + ggplot2::scale_x_continuous(breaks = br[[1]]) + ggplot2::scale_y_continuous(breaks = br[[2]]) +
        private$.mdAxisLabels("Probability density") +
        ggplot2::labs(x = bquote(theta[.(ax[1])] ~ "/" ~ italic(b)[.(ax[1])]), y = bquote(theta[.(ax[2])] ~ "/" ~ italic(b)[.(ax[2])]))
      private$.mdDraw(p)
    },

    .md_modal = function(model) {
      if (!private$.mdNeeds()) return(TRUE)
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      index <- private$.plotIndices()
      grid <- private$.mdGrid(range, 25L)
      names <- colnames(model@Data$data)
      mins <- model@Data$mins
      K <- as.numeric(mirt::extract.mirt(model, "K"))
      values <- seq(min(mins), max(mins + K - 1))
      d <- do.call(rbind, lapply(index, function(i) {
        P <- mirt::probtrace(mirt::extract.item(model, i), grid$Theta)
        cat <- mins[i] + max.col(P, ties.method = "first") - 1L
        data.frame(grid$df, item = names[i], value = cat)
      }))
      d$item_f <- factor(private$.mdQuoted(d$item), levels = private$.mdQuoted(names[index]))
      d$item <- factor(d$item, levels = names[index])
      d$category <- factor(d$value, levels = values)
      d$height <- d$value - min(values) + 1
      p <- ggplot2::ggplot(d, ggplot2::aes(x = t1, y = t2, z = height, fill = category)) +
        ggcube::geom_col_3d(colour = NA, light = "none") +
        ggplot2::scale_fill_manual(name = "Answer category", values = stats::setNames(private$.ggPalette(length(values)), values), drop = FALSE) +
        ggcube::scale_z_continuous(breaks = seq_along(values), labels = values) +
        private$.mdAxisLabels("Modal category")
      vars <- c(if (length(index) > 1L) "item_f", grid$facets)
      if (length(vars)) p <- p + private$.mdFacet(vars, ncol = min(2L, max(2L, length(index))))
      if (length(index) == 1L) p <- p + private$.ggItemName(names[index])
      private$.mdDraw(p, legend = TRUE)
    },

    .md_guttman = function(model) {
      if (!private$.mdNeeds()) return(TRUE)
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      grid <- private$.mdGrid(range, 45L)
      b <- tryCatch(as.numeric(mirt::MDIFF(model)[, 1]), error = function(e) NULL)
      E <- tryCatch(mirt::expected.test(model, grid$Theta, individual = TRUE, mins = TRUE), error = function(e) NULL)
      if (is.null(b) || is.null(E)) {
        private$.drawMessage("Not available", "The Guttman scalogram could not be drawn for the selected model and data.")
        return(TRUE)
      }
      names <- colnames(model@Data$data)
      K <- mirt::extract.mirt(model, "K"); mins <- model@Data$mins
      ord <- order(b)
      d <- do.call(rbind, lapply(seq_along(ord), function(k) data.frame(grid$df, layer = k, surface = names[ord[k]], expected = E[, ord[k]])))
      low <- min(mins); high <- max(mins + K - 1)
      p <- ggplot2::ggplot() +
        ggcube::geom_surface_3d(data = d, ggplot2::aes(x = t1, y = t2, z = layer, fill = expected, colour = expected, group = surface),
                                linewidth = 0.2, light = "none") +
        ggplot2::scale_colour_gradientn(colours = private$.guttmanPalette(), limits = c(low, high), guide = "none") +
        ggplot2::scale_fill_gradientn(colours = private$.guttmanPalette(), limits = c(low, high), name = "Expected item score",
                                      breaks = if (high - low <= 8) seq(low, high) else ggplot2::waiver()) +
        ggcube::scale_z_continuous(breaks = seq_along(ord), labels = names[ord]) +
        private$.mdFacet(grid$facets) + private$.mdAxisLabels("Item")
      private$.mdDraw(p, legend = TRUE)
    },

    .loadings_plot = function(image, ...) {
      model <- private$.plotModel()
      if (is.null(model)) return(FALSE)
      D <- private$.mdNdim()
      if (!(D %in% c(2L, 3L))) {
        private$.drawMessage("Not available", "The plot of the standardized loadings is drawn for models with two or three dimensions.")
        return(TRUE)
      }
      s <- private$.mdSummary(model)
      L <- if (is.null(s)) NULL else s$rotF
      if (is.null(L) || ncol(L) != D) {
        private$.drawMessage("Not available", "The standardized loadings could not be computed for the selected model.")
        return(TRUE)
      }
      d <- data.frame(L[, seq_len(D), drop = FALSE], item = rownames(L))
      names(d)[seq_len(D)] <- paste0("l", seq_len(D))
      lab <- function(k) bquote(lambda^"*" ~ (theta[.(k)]))
      if (D == 2L) {
        if (!private$.needPackages(c("ggplot2", "ggrepel"))) return(TRUE)
        p <- ggplot2::ggplot(d, ggplot2::aes(x = l1, y = l2, label = item)) +
          ggplot2::geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) +
          ggplot2::geom_vline(xintercept = 0, colour = "grey70", linewidth = 0.3) +
          ggplot2::geom_point(colour = "black", size = 2) +
          ggrepel::geom_text_repel(seed = 1, size = 14 / ggplot2::.pt, colour = "black", max.overlaps = Inf) +
          ggplot2::labs(x = lab(1), y = lab(2)) + private$.ggTheme()
        return(private$.ggPrint(p))
      }
      if (!private$.mdNeeds()) return(TRUE)
      p <- ggplot2::ggplot(d, ggplot2::aes(x = l1, y = l2, z = l3)) +
        ggcube::geom_point_3d(colour = "black", size = 2) +
        ggcube::geom_text_3d(ggplot2::aes(label = item), size = 14 / ggplot2::.pt, colour = "black") +
        ggplot2::labs(x = lab(1), y = lab(2), z = lab(3))
      private$.mdDraw(p)
    },

    .mdSizeImages = function() {
      res <- private$.res()
      resize <- function(name, size) { el <- res[[name]]; if (!is.null(el)) private$.setImageSize(el, round(0.82 * size[1]), round(0.82 * size[2])) }
      pd <- private$.mdPlotDims()
      n_vary <- if (length(pd$vary)) length(pd$values)^length(pd$vary) else 1L
      n <- max(1L, length(tryCatch(private$.plotIndices(), error = function(e) 1L)))
      facet_items <- n > 1L && private$.facetItems()
      k <- tryCatch(private$.ggCategoryCount(), error = function(e) 4L)
      if (is.null(k)) k <- 2L
      if (length(k) != 1L || !is.finite(k) || k < 1) k <- 2L
      panels <- function(rows, cols) c(120 + 330 * cols, 140 + 320 * rows)
      grid_of <- function(count) { cols <- min(2L, count); c(ceiling(count / cols), cols) }
      layout <- function(items, cats) {
        count <- items * cats * n_vary
        if (count == 1L) return(c(600, 600))
        if (items * cats == 1L || n_vary == 1L) { g <- grid_of(count); return(panels(g[1], g[2])) }
        panels(items, cats * n_vary)
      }
      legend <- c(0, 60)
      several <- n > 1L && !facet_items
      cats <- if (isTRUE(self$options$facet_cats)) k else 1L
      resize("icc_plot", layout(if (facet_items) n else 1L, 1L) + if (several) legend else 0)
      resize("iic_plot", layout(if (facet_items) n else 1L, 1L) + if (several) legend else 0)
      resize("ccc_plot", layout(if (facet_items) n else 1L, cats) + legend)
      resize("occ_plot", layout(if (facet_items) n else 1L, cats) + legend)
      resize("modal_plot", layout(n, 1L) + legend)
      for (name in c("tcc_plot", "tic_plot", "infoloss_plot")) resize(name, layout(1L, 1L))
      for (single in c("ab_plot", "theta_plot", "wright_plot", "loadings_plot", "testfit_plot")) resize(single, c(600, 600))
    },

    .blCutoffs = function() {
      D <- private$.mdNdim()
      if (D < 1) return(numeric(0))
      rows <- self$options$bl_dims
      parse <- function(k) {
        if (k > length(rows) || !isTRUE(rows[[k]]$use)) return(NULL)
        v <- suppressWarnings(as.numeric(rows[[k]]$cutoff))
        if (length(v) == 1 && is.finite(v)) v else NA_real_
      }
      v <- vapply(seq_len(D), function(k) { x <- parse(k); if (is.null(x)) NA_real_ else x }, 0)
      given <- vapply(seq_len(D), function(k) !is.null(parse(k)), TRUE)
      names(v) <- private$.mdDimNames()[seq_len(D)]
      attr(v, "given") <- given
      v
    },

    .blCutoffAny = function() { v <- private$.blCutoffs(); if (any(attr(v, "given"))) v else NULL },

    .blCutoffValid = function() { v <- private$.blCutoffs(); all(is.finite(v[attr(v, "given")])) },

    .blUnitTitle = function() "Dimension",

    .blDimItems = function(model) {
      names <- colnames(model@Data$data)
      D <- private$.mdNdim()
      if (private$.mdConfirmatory()) {
        boxes <- private$.mdBoxes()
        return(lapply(boxes, function(j) which(names %in% private$.mdDimVars(j))))
      }
      L <- private$.mdSummary(model)$rotF
      if (is.null(L)) return(NULL)
      top <- apply(abs(L[, seq_len(D), drop = FALSE]), 1, which.max)
      lapply(seq_len(D), function(k) which(top == k))
    },

    .blUnits = function(model) {
      v <- private$.blCutoffs()
      given <- attr(v, "given")
      if (!any(given) || !all(is.finite(v[given]))) return(list())
      items <- private$.blDimItems(model)
      rows <- private$.blRows(model)
      units <- list()
      for (k in which(given))
        if (!is.null(items) && length(items[[k]]))
          units[[length(units) + 1L]] <- list(label = names(v)[k], dim = k, model = model, rows = rows, items = items[[k]], cutoff = v[[k]])
      units
    },

    .blFlagUnits = function() {
      v <- private$.blCutoffs()
      given <- attr(v, "given")
      lapply(which(given & is.finite(v)), function(k) list(label = names(v)[k], cutoff = v[[k]]))
    },

    .blCompute = function(model, items) {
      S <- private$.blScores(model)
      if (is.null(S)) return(NULL)
      S <- S[, items, drop = FALSE]
      answered <- !is.na(S)
      some <- rowSums(answered) > 0
      X <- rowSums(S, na.rm = TRUE)
      X[!some] <- NA_real_
      method <- private$.factorScoreMethod()
      args <- c(list(model, method = if (identical(method, "WML")) "WLE" else method, verbose = FALSE),
                if (identical(method, "EAP")) private$.densityArgs())
      theta <- tryCatch(suppressWarnings(as.matrix(do.call(mirt::fscores, args))), error = function(e) NULL)
      acov <- tryCatch(suppressWarnings(do.call(mirt::fscores, c(args, list(return.acov = TRUE)))), error = function(e) NULL)
      cm <- model@Data$completely_missing
      if (length(cm) && !is.null(theta) && nrow(theta) == nrow(S) + length(cm)) theta <- theta[-cm, , drop = FALSE]
      if (length(cm) && !is.null(acov) && length(acov) == nrow(S) + length(cm)) acov <- acov[-cm]
      if (is.null(theta) || is.null(acov) || nrow(theta) != nrow(S) || length(acov) != nrow(S)) return(NULL)
      D <- ncol(theta)
      bad_est <- !apply(is.finite(theta), 1, all) | !vapply(acov, function(a) all(is.finite(a)), TRUE)
      theta[bad_est, ] <- 0
      for (i in which(bad_est)) acov[[i]] <- diag(1e-6, D)
      R <- 200L
      alpha <- 1 - private$.blLevel() / 100
      z <- private$.withFixedSeed(matrix(stats::rnorm(R * D), R, D))
      L <- U <- rep(NA_real_, nrow(S))
      draws <- do.call(rbind, lapply(seq_len(nrow(S)), function(i) {
        C <- tryCatch(chol(acov[[i]] + diag(1e-10, D)), error = function(e) diag(sqrt(pmax(diag(acov[[i]]), 0)), D))
        sweep(z %*% C, 2, theta[i, ], "+")
      }))
      E <- matrix(0, nrow(S), R)
      for (k in seq_along(items)) {
        e <- matrix(private$.blExpectedItem(model, items[k], draws), nrow(S), R, byrow = TRUE)
        E <- E + e * answered[, k]
      }
      L <- apply(E, 1, stats::quantile, probs = alpha / 2, names = FALSE)
      U <- apply(E, 1, stats::quantile, probs = 1 - alpha / 2, names = FALSE)
      bad <- !some | bad_est
      L[bad] <- NA_real_; U[bad] <- NA_real_
      list(X = X, L = L, U = U, method = method)
    },

    .mdCenter = function() {
      if (private$.mdNdim() < 2L) return(NULL)
      a <- private$.mdAngles()
      pd <- private$.mdPlotDims()
      if (!is.null(pd$problem)) return(NULL)
      near <- function(x, v) isTRUE(abs(x - v) < 1e-9)
      if (near(a$roll, -90) && near(a$pitch, 0) && near(a$yaw, 0)) return(pd$axes[1])
      if (near(a$roll, -90) && near(a$pitch, 0) && near(a$yaw, 90)) return(pd$axes[2])
      NULL
    },

    .mdCenterTheta = function(theta, k = private$.mdCenter()) {
      D <- private$.mdNdim()
      Theta <- matrix(0, length(theta), D)
      fixed <- private$.mdPlotDims()$fixed
      for (j in names(fixed)) Theta[, as.integer(j)] <- fixed[[j]]
      Theta[, k] <- theta
      Theta
    },

    .rangeDim = function() private$.mdCenter(),

    .mdCenterDegrees = function(k = private$.mdCenter()) { deg <- rep(90, private$.mdNdim()); deg[k] <- 0; deg },

    .md2D = function(model, what) {
      k <- private$.mdCenter()
      range <- private$.plotRangeDim(k)
      if (is.null(range)) return(TRUE)
      theta <- seq(range[1], range[2], length.out = 241)
      Theta <- private$.mdCenterTheta(theta, k)
      deg <- private$.mdCenterDegrees(k)
      names <- colnames(model@Data$data); mins <- model@Data$mins
      xlab <- bquote(theta[.(k)])
      index <- private$.plotIndices()
      L <- private$.ggLabels
      one <- function(d, ylab, colour = NULL, by = NULL, legend = NULL, facet = FALSE) {
        p <- ggplot2::ggplot(d, ggplot2::aes(x = theta, y = y))
        if (is.null(by)) p <- p + ggplot2::geom_line(colour = colour, linewidth = 1)
        else p <- p + ggplot2::geom_line(ggplot2::aes(colour = .data[[by]], group = interaction(.data[[by]], item)), linewidth = 1) +
          ggplot2::scale_colour_manual(name = legend, values = private$.ggPalette(length(unique(d[[by]]))))
        if (facet) p <- p + ggplot2::facet_wrap(~ item, ncol = 1)
        if (identical(ylab, L$prob)) p <- p + ggplot2::coord_cartesian(ylim = c(0, 1))
        else if (identical(ylab, L$score)) p <- p + ggplot2::coord_cartesian(ylim = if (what %in% c("score")) private$.scoreLimits(model)
                                                                                    else private$.scoreLimits(model, index))
        p <- p + ggplot2::labs(x = xlab, y = ylab) + private$.ggTheme(legend = !is.null(by))
        private$.ggDraw(p)
      }
      item_rows <- function(f) do.call(rbind, lapply(index, function(i) {
        it <- mirt::extract.item(model, i)
        out <- f(it, i)
        if (is.null(out)) NULL else data.frame(theta = theta, item = names[i], out, stringsAsFactors = FALSE)
      }))
      if (what %in% c("icc", "info")) {
        d <- item_rows(function(it, i) {
          y <- if (what == "info") as.numeric(mirt::iteminfo(it, Theta, degrees = deg))
               else { P <- mirt::probtrace(it, Theta); if (private$.polytomousType()) mirt::expected.item(it, Theta, min = mins[i]) else P[, ncol(P)] }
          data.frame(y = y)
        })
        ylab <- if (what == "info") L$info else if (private$.polytomousType()) L$score else L$prob
        colour <- private$.ggColour(if (what == "info") "info" else "curve")
        return(if (length(index) > 1) one(d, ylab, by = "item", legend = "Item") else one(d, ylab, colour))
      }
      if (what %in% c("ccc", "occ")) {
        cumulative <- private$.type() %in% private$.occCumulative
        d <- do.call(rbind, lapply(index, function(i) {
          it <- mirt::extract.item(model, i); P <- mirt::probtrace(it, Theta); K <- ncol(P)
          if (what == "ccc") return(do.call(rbind, lapply(seq_len(K), function(c) data.frame(theta = theta, item = names[i], category = as.character(mins[i] + c - 1), y = P[, c]))))
          if (K < 2) return(NULL)
          do.call(rbind, lapply(2:K, function(c) data.frame(theta = theta, item = names[i], category = as.character(mins[i] + c - 1),
                                                           y = if (cumulative) rowSums(P[, c:K, drop = FALSE]) else P[, c] / (P[, c] + P[, c - 1]))))
        }))
        if (is.null(d)) { private$.drawMessage("Not available", "The curves could not be computed for the selected items."); return(TRUE) }
        d$category <- factor(d$category, levels = unique(d$category[order(as.numeric(d$category))]))
        return(one(d, L$prob, by = "category", legend = "Category", facet = length(index) > 1))
      }
      if (what %in% c("score", "testinfo", "loss")) {
        y <- switch(what,
          score = as.numeric(mirt::expected.test(model, Theta)),
          testinfo = as.numeric(mirt::testinfo(model, Theta, degrees = deg)),
          loss = {
            keep <- setdiff(seq_len(ncol(model@Data$data)), private$.chosenIndices(self$options$loss_items))
            as.numeric(mirt::testinfo(model, Theta, degrees = deg, which.items = keep) - mirt::testinfo(model, Theta, degrees = deg))
          })
        ylab <- switch(what, score = L$score, testinfo = L$test_info, loss = L$loss)
        return(one(data.frame(theta = theta, y = y, item = "test"), ylab, private$.ggColour(if (what == "score") "curve" else "info")))
      }
      if (identical(what, "theta")) {
        est <- tryCatch(as.matrix(do.call(mirt::fscores, list(model, method = private$.factorScoreMethod(), rotate = "none"))), error = function(e) NULL)
        v <- if (is.null(est) || ncol(est) < k) numeric(0) else est[, k]
        v <- v[is.finite(v)]
        if (length(v) < 2) { private$.drawMessage("Not available", "There are not enough finite estimates of the latent traits."); return(TRUE) }
        p <- ggplot2::ggplot(data.frame(theta = v), ggplot2::aes(x = theta)) +
          ggplot2::geom_density(fill = private$.ggColour("curve"), colour = private$.ggColour("curve"), alpha = 0.25) + ggplot2::coord_cartesian(xlim = range) +
          ggplot2::labs(x = xlab, y = "Probability density") + private$.ggTheme()
        return(private$.ggDraw(p))
      }
      FALSE
    },

    .mdBaseTypes = c("Rasch", "2PL", "3PL", "4PL", "graded"),

    .mdBaseMD = function() identical(as.character(private$.ggOption("md_base")), "md") && private$.type() %in% private$.mdBaseTypes,

    .mdMapCache = NULL,

    .plotRotCache = NULL,

    .plotModel = function() {
      model <- private$.plotModelUni()
      rotation <- private$.mdRotation()
      if (is.null(model) || identical(rotation, "none") || !isTRUE(tryCatch(model@Options$exploratory, error = function(e) FALSE)))
        return(model)
      key <- tryCatch(paste(rotation, format(model@Fit$logLik, digits = 12), paste(round(mirt::extract.mirt(model, "parvec"), 8), collapse = ",")),
                      error = function(e) NULL)
      if (!is.null(key) && !is.null(private$.plotRotCache) && identical(private$.plotRotCache$key, key)) return(private$.plotRotCache$value)
      value <- tryCatch(private$.mdRotatedModel(model, rotation), error = function(e) model)
      private$.plotRotCache <- list(key = key, value = value)
      value
    },

    .mdRotatedModel = function(model, rotation) {
      cf <- NULL; Phi <- NULL
      invisible(utils::capture.output({
        cf <- mirt::coef(model, rotate = rotation, verbose = FALSE)
        Phi <- mirt::summary(model, rotate = rotation, verbose = FALSE)$fcor
      }))
      J <- ncol(model@Data$data)
      for (i in seq_len(J)) {
        p <- model@ParObjects$pars[[i]]
        w <- grep("^a[0-9]+$", p@parnames)
        if (length(w)) p@par[w] <- as.numeric(cf[[i]][1, p@parnames[w]])
        model@ParObjects$pars[[i]] <- p
      }
      g <- model@ParObjects$pars[[J + 1L]]
      D <- ncol(Phi)
      if (!is.null(Phi))
        for (r in seq_len(D)) for (c in seq_len(r)) g@par[g@parnames == paste0("COV_", r, c)] <- Phi[r, c]
      model@ParObjects$pars[[J + 1L]] <- g
      model@Options$exploratory <- FALSE
      model
    },

    .mdMap = function() {
      center <- private$.mdCenter()
      if (!private$.mdBaseMD() && is.null(center)) return(NULL)
      model <- if (!is.null(center)) private$.plotModel() else private$.plotModelUni()
      if (is.null(model)) return(NULL)
      key <- paste(c(private$.modelSignature(), center, private$.mdRotation()), collapse = "|")
      if (!is.null(center)) {
        if (!is.null(private$.mdMapCache) && identical(private$.mdMapCache$key, key)) return(private$.mdMapCache$value)
        value <- tryCatch({
          cf <- mirt::coef(model, simplify = TRUE)$items
          ak <- cf[, paste0("a", center)]
          dcols <- grep("^d[0-9]*$", colnames(cf))
          dm <- if (length(dcols)) rowMeans(cf[, dcols, drop = FALSE], na.rm = TRUE) else rep(NA_real_, nrow(cf))
          comp <- rep(0, private$.mdNdim()); comp[center] <- 1
          list(comp = comp, a = as.numeric(ak), b = ifelse(abs(ak) > 1e-6, -dm / ak, NA_real_), center = center)
        }, error = function(e) NULL)
        private$.mdMapCache <- list(key = key, value = value)
        return(value)
      }
      if (!is.null(private$.mdMapCache) && identical(private$.mdMapCache$key, key)) return(private$.mdMapCache$value)
      value <- tryCatch({
        cf <- mirt::coef(model, simplify = TRUE)$items
        A <- cf[, grep("^a[0-9]+$", colnames(cf)), drop = FALSE]
        comp <- colSums(A)
        comp <- comp / sqrt(sum(comp^2))
        d <- as.matrix(mirt::MDIFF(model))
        list(comp = comp, a = as.numeric(mirt::MDISC(model)), b = rowMeans(d, na.rm = TRUE))
      }, error = function(e) NULL)
      private$.mdMapCache <- list(key = key, value = value)
      value
    },

    .fitErrorTextUni = function() {
      text <- private$.lastFitError
      if (is.null(text) || !nzchar(trimws(text)))
        return("")
      text <- trimws(gsub("[[:space:]]+", " ", text))
      if (nchar(text) > 200)
        text <- paste0(substr(text, 1, 197), "...")
      paste0(" mirt said: ", text, if (grepl("[.!?]$", text)) "" else ".")
    },

    .altNestedUni = function() {
      alt <- private$.altBase()
      cur <- private$.currentBase()
      if (is.na(alt))
        return(FALSE)
      if (alt %in% c("grsm", "rsm", "pcm", "gum", "hcm"))
        return(alt %in% private$.altPoly[[cur]] &&
                 (is.null(private$.categoryCounts()) || is.null(private$.variantProblem(alt))))
      if (!cur %in% names(private$.altRank) || private$.altRank[[alt]] >= private$.altRank[[cur]])
        return(FALSE)
      !(private$.nested() && is.na(private$.altType()))
    },

    .altProblemUni = function() {
      alt <- private$.altBase()
      cur <- private$.currentBase()
      if (is.na(alt) || private$.altNested())
        return(NULL)
      if (alt %in% c("grsm", "rsm", "pcm", "gum", "hcm")) {
        if (is.null(private$.altPoly[[cur]]))
          return("No model is nested in the current model.")
        if (alt %in% private$.altPoly[[cur]])
          return(private$.variantProblem(alt))
        return("The alternative model is not nested in the current model.")
      }
      if (!cur %in% names(private$.altRank)) {
        if (!is.null(private$.altPoly[[cur]]))
          return("The alternative model is not nested in the current model.")
        return("No model is nested in the current model.")
      }
      if (cur == "Rasch")
        return("No model is nested in the current model.")
      if (private$.altRank[[alt]] < private$.altRank[[cur]])
        return("The alternative model has no nested logistic version.")
      "The alternative model is not nested in the current model."
    },

    .altTypeUni = function() {
      type <- private$.altBase()
      if (is.na(type))
        return(NA_character_)
      if (type %in% c("grsm", "rsm", "pcm", "gum", "hcm"))
        return(private$.mirtTypeOf(type))
      if (!private$.nested())
        return(type)
      unname(private$.nestedTypes[type])
    },

    .plotModelUni = function() {
      state <- private$.stateOf(private$.res()$modelState)
      if (is.null(state))
        return(NULL)
      state$model
    },

    .coefTitlesUni = function(itemtype, titles, slope = FALSE) {
      raw    <- names(titles)
      titles <- unname(titles)

      if (slope) {
        titles[raw == "a1"] <- "a"
        numbered <- grepl("^[A-Za-z]+[0-9]+$", raw) & raw != "a1"
        titles[numbered] <- sub("^([A-Za-z]+)([0-9]+)$", "\\1<sub>\\2</sub>", raw[numbered])
        logrho <- grepl("^log_rho[0-9]+$", raw)
        titles[logrho] <- if (sum(logrho) == 1) "ln \u03c1" else sprintf("ln \u03c1<sub>%s</sub>", sub("^log_rho", "", raw[logrho]))
        return(titles)
      }

      symbols <- switch(itemtype,
        ideal   = c(a1 = "\u03b1"),
        gpcmIRT = c(a1 = "a"),
        ggum    = c(a1 = "\u03b1", b1 = "\u03b4"),
        gum     = c(b1 = "\u03b4"),
        grsm    = c(a1 = "a", c = "\u03b4"),
        rsm     = c(c = "\u03b4"),
        pcm     = c(a1 = "a"),
        ULL     = c(eta1 = "a"),
        character())
      symbol <- raw %in% names(symbols)
      titles[symbol] <- unname(symbols[raw[symbol]])

      if (itemtype %in% c("ghcm", "hcm")) {
        rho <- grepl("^rho[0-9]+$", raw)
        titles[rho] <- if (sum(rho) == 1) "\u03c1" else sprintf("\u03c1<sub>%s</sub>", sub("^rho", "", raw[rho]))
      }

      if (itemtype %in% c("graded", "gpcmIRT", "nominal", "ggum", "grsm", "rsm", "pcm", "gum"))
        titles[!symbol] <- sub("^([A-Za-z]+)([0-9]+)$", "\\1<sub>\\2</sub>", titles[!symbol])

      if (itemtype %in% private$.nestedTypes) {
        numbered <- grepl("^[ac][0-9]+$", raw)
        titles[numbered] <- sub("^([a-z])([0-9]+)$", "\\1<sub>\\2</sub>", raw[numbered])
      }

      if (identical(itemtype, "ULL")) {
        threshold <- grepl("^log_lambda[0-9]+$", raw)
        titles[threshold] <- if (sum(threshold) == 1) "b"
                             else sprintf("b<sub>%s</sub>", sub("^log_lambda", "", raw[threshold]))
      }
      titles
    },

    .nnProblemUni = function() {
      if (is.na(private$.nnBase()))
        return(NULL)
      type <- private$.nnType()
      if (is.na(type))
        return("The alternative model has no nested logistic version.")
      if (grepl("NRM$", type) && private$.binaryScoring())
        return("The nested logistic model needs the responses as they are: it cannot be compared with a model fitted to the responses scored by the scoring key.")
      if (grepl("NRM$", type) && isTRUE(tryCatch(nrow(self$data) > 0, error = function(e) FALSE))) {
        key <- tryCatch(private$.keyResult(), error = function(e) NULL)
        if (!is.null(key) && !is.null(key$problem))
          return(key$problem)
      }
      if (identical(type, private$.mirtType()) && identical(private$.nnModel(), private$.mirtModel()))
        return("The alternative model is the current model.")
      if (!is.null(private$.knownThetaVar()))
        return("The tests are not available when fixed ability estimates are used.")
      if (!requireNamespace("nonnest2", quietly = TRUE))
        return("The tests need the R package nonnest2, which is not installed.")
      NULL
    },

    .ggCurves = function() FALSE,

    .testfit_plot = function(image_testfit, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      return(private$.gg_testfit(plotData))

      testfit_plot <- do.call(plot, c(list(plotData, type = "EAPsum", na.rm = TRUE),
                                      private$.densityArgs()))
      print(testfit_plot)
      TRUE
    }
  ))
)

jamirtFinalize(IRTMDClass)
