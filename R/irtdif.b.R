IRTDIFClass <- R6::R6Class(
  "IRTDIFClass",
  inherit = IRTDIFBase,
  private = jamirtMerge(jamirtSharedPrivate, list(
    .refreshExtra = function(usable, ready, model_ok) private$.difDisplay(ready, model_ok),

    .ldCorrTitleFor = function(group) paste(private$.ldCorrLabel(), "residual correlations for group", group),

    .coefTables = function() c("Coefs", "CoefsC", "CoefsA"),

    .plotOverride = function(kind, model) {
      switch(kind,
        theta = private$.gg_thetaGroups(model),
        test_fit_curve = private$.gg_testfitcurveGroups(model),
        itemfit = private$.gg_fitGroups(model, "item"),
        catfit = private$.gg_fitGroups(model, "category"),
        NULL)
    },

    .runStart = function() {
      if (!is.null(private$.groupSelectProblem()))
        jmvcore::reject(private$.groupSelectProblem())
    },

    .runStage = function(fit, stage) {
      if (identical(stage, "before")) {
        private$.difFill(fit)
        private$.fillDsf()
        private$.fillEffects(fit)
        private$.fillRmsd()
        private$.fillDTF()
        private$.prepareDtfPlot()
        private$.fillLatentTest()
      }
      if (identical(stage, "coefs"))
        private$.fillCoefsExtra(fit, compute = TRUE)
    },

    .postInitExtra = function() try(private$.fillCoefsExtraFromCache(), silent = TRUE),

    .initStart = function() private$.addGroupTables(),

    .modelView = function(model) if (!is.null(private$.plotGroup)) private$.groupModel(model, private$.plotGroup) else model,

    .latentFixable = function() FALSE,

    .dropStaleExtra = function() {
      private$.res()$seModelState2$setState(NULL)
      private$.res()$seModelState3$setState(NULL)
    },

    .coefView = function(cl) {
      g <- private$.gview
      if (!is.null(g) && g %in% names(cl))
        cl <- cl[[g]]
      cl
    },

    .sizeExtraImages = function() private$.sizeDifImages(),

    .pfRowCount = function(data) nrow(data$data) + length(data$completely_missing),

    .gview = NULL,

    .coefName = "Coefs",

    .coefsDoneC = FALSE,

    .coefsDoneA = FALSE,

    .coefsEl = function() private$.res()[[private$.coefName]],

    .seHolder = function() private$.res()[[switch(private$.coefName, CoefsC = "seModelState2", CoefsA = "seModelState3", "seModelState")]],

    .groupVar = function() {
      g <- self$options$group
      if (is.null(g) || length(g) != 1 || is.na(g) || !nzchar(g))
        return(NULL)
      as.character(g)
    },

    .groupRaw = function() {
      v <- private$.groupVar()
      if (is.null(v) || !(v %in% names(self$data)))
        return(NULL)
      x <- self$data[[v]]
      f <- if (is.factor(x)) x else factor(x)
      if (length(f) > 0) f <- droplevels(f)
      left <- private$.groupsLeftOut(levels(f))
      if (length(left) > 0)
        f <- factor(f, levels = setdiff(levels(f), left))
      f
    },

    .groupSelectProblem = function() {
      v <- private$.groupVar()
      if (is.null(v) || !(v %in% names(self$data)))
        return(NULL)
      x <- self$data[[v]]
      lv <- levels(droplevels(if (is.factor(x)) x else factor(x)))
      left <- private$.groupsLeftOut(lv)
      if (length(left) > 0 && length(lv) - length(left) < 2)
        "Fewer than two groups are selected: select at least two in \"Select groups\"."
      else NULL
    },

    .groupsLeftOut = function(lv) {
      if (length(lv) <= 2L) return(character())
      rows <- self$options$group_select
      if (!is.list(rows) || length(rows) == 0L) return(character())
      out <- character()
      for (row in rows)
        if (is.list(row) && !is.null(row$level) && identical(row$include, FALSE))
          out <- c(out, as.character(row$level))
      intersect(out, lv)
    },

    .groupFocal = function() {
      f <- private$.groupRaw()
      if (is.null(f))
        return(NULL)
      lv <- levels(f)
      sel <- self$options$focal_group
      if (!is.null(sel) && length(sel) == 1 && !is.na(sel) && sel %in% lv) as.character(sel) else lv[1]
    },

    .groupLevels = function() {
      f <- private$.groupRaw()
      if (is.null(f))
        return(character())
      focal <- private$.groupFocal()
      c(focal, setdiff(levels(f), focal))
    },

    .groupVector = function() {
      f <- private$.groupRaw()
      lv <- private$.groupLevels()
      x <- as.character(f)
      x[is.na(x)] <- lv[1]
      factor(x, levels = lv)
    },

    .groupMissing = function() {
      f <- private$.groupRaw()
      if (is.null(f)) logical() else is.na(f)
    },

    .groupsReady = function() length(private$.groupLevels()) >= 2,

    .blankMissingGroup = function(data) {
      miss <- private$.groupMissing()
      if (length(miss) == nrow(data) && any(miss))
        data[miss, ] <- NA
      data
    },

    .nGroups = function() length(private$.groupLevels()),

    .gKey = function(item, group) paste0(item, "|", group),

    .arrayNames = c("ItemFit", "LDChi", "LDG2", "LDCorr"),

    .eachGroup = function(fun, model = NULL) {
      idx <- private$.res()
      names_ <- private$.arrayNames
      arrays <- mget(names_, envir = idx)
      on.exit({
        for (n in names_) assign(n, arrays[[n]], envir = idx)
        private$.gview <- NULL
      }, add = TRUE)
      groups <- private$.groupLevels()
      for (i in seq_along(groups)) {
        tables <- lapply(arrays, function(a) tryCatch(a$get(key = groups[i]), error = function(e) NULL))
        if (any(vapply(tables, is.null, TRUE)))
          next
        for (n in names_) assign(n, tables[[n]], envir = idx)
        private$.gview <- groups[i]
        gm <- if (is.null(model)) NULL else private$.groupModel(model, i)
        fun(groups[i], gm)
      }
      invisible(NULL)
    },

    .addGroupTables = function() {
      if (!private$.itemsReady())
        return()
      res <- private$.res()
      for (name in private$.arrayNames) {
        array <- res[[name]]
        if (length(array$items) == 0)
          for (g in private$.groupLevels())
            array$addItem(key = g)
      }
    },

    .groupModel = function(model, i) {
      tryCatch(private$.extractGroupModel(model, i), error = function(e) NULL)
    },

    .extractGroupModel = function(x, i) {
      groupNames <- mirt::extract.mirt(x, "groupNames")
      vals <- mirt::mod2values(x)
      vals <- vals[vals$group == groupNames[i], ]
      vals <- vals[vals$name != "PI", ]
      dat <- mirt::extract.mirt(x, "data")
      nfact <- mirt::extract.mirt(x, "nfact")
      K <- mirt::extract.mirt(x, "K")
      itemtype <- mirt::extract.mirt(x, "itemtype")
      mins <- mirt::extract.mirt(x, "mins")
      pick <- mirt::extract.mirt(x, "group") == groupNames[i]
      if (!any(pick))
        pick[] <- TRUE
      raw <- dat[pick, , drop = FALSE]
      categories <- lapply(seq_len(ncol(dat)), function(j) sort(unique(dat[, j])))
      key <- list()
      correct <- NULL
      if (grepl("NRM$", private$.mirtType())) {
        key <- private$.keyForGroup(groupNames[i])
        given <- key$key
        if (!is.null(given) && length(given) == ncol(dat))
          correct <- vapply(seq_along(given), function(j) {
            position <- match(given[j], categories[[j]])
            if (is.na(position)) 1L else as.integer(position)
          }, 1L)
      }
      sv <- do.call(mirt::mirt, c(list(raw, nfact, itemtype = itemtype, pars = "values", technical = list(customK = K)), key))
      sv$value <- vals$value
      sv$est <- vals$est
      constrain <- lapply(mirt::extract.mirt(x, "constrain"), function(cs) cs - vals$parnum[1L] - 1L)
      if (length(constrain)) {
        for (k in length(constrain):1L)
          if (!all(constrain[[k]] %in% sv$parnum))
            constrain[[k]] <- NULL
      }
      out <- do.call(mirt::mirt, c(list(raw, nfact, itemtype = itemtype, pars = sv, technical = list(customK = K, warn = FALSE, mins = mins),
                                        TOL = NaN, quadpts = 1L, constrain = constrain), key))
      points <- tryCatch(x@Options$quadpts, error = function(e) NULL)
      if (length(points) == 1)
        out@Options$quadpts <- points
      if (!is.null(correct)) {
        for (j in seq_along(correct)) {
          item <- out@ParObjects$pars[[j]]
          if (methods::.hasSlot(item, "correctcat") && !identical(as.integer(item@correctcat), correct[j])) {
            item@correctcat <- correct[j]
            out@ParObjects$pars[[j]] <- item
          }
        }
      }
      itemloc <- out@Model$itemloc
      fulldata <- out@Data$fulldata[[1L]]
      for (j in seq_len(ncol(raw))) {
        position <- match(raw[, j], categories[[j]])
        block <- matrix(0L, nrow(raw), K[j])
        for (k in seq_len(K[j]))
          block[, k] <- as.integer(!is.na(position) & position == k)
        fulldata[, itemloc[j]:(itemloc[j + 1L] - 1L)] <- block
      }
      out@Data$fulldata[[1L]] <- fulldata
      out
    },

    .keyMaxGroups = 8L,

    .keyLevels = function() {
      v <- private$.groupVar()
      if (is.null(v) || !(v %in% names(self$data)))
        return(character())
      x <- self$data[[v]]
      levels(if (is.factor(x)) x else factor(x))
    },

    .keyColumn = function(group) {
      k <- match(group, private$.keyLevels())
      if (is.na(k)) NA_character_ else if (k == 1L) "key" else paste0("key", k)
    },

    .keyTexts = function(columns) {
      items <- private$.asChr(self$options$items)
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

    .computeScoringKey = function() {
      items <- private$.asChr(self$options$items)
      groups <- private$.groupLevels()
      if (length(groups) < 2L)
        return(private$.computeScoringKeySingle())
      if (isTRUE(self$options$key_per_group)) {
        position <- match(groups, private$.keyLevels())
        if (anyNA(position) || any(position > private$.keyMaxGroups))
          return(list(problem = sprintf(
            "The table \"Scoring key\" has columns for the first %d levels of the grouping variable only: the scoring key cannot be used for the group %s.",
            private$.keyMaxGroups, private$.listItems(groups[is.na(position) | position > private$.keyMaxGroups]))))
        columns <- vapply(groups, private$.keyColumn, "")
      } else {
        columns <- stats::setNames(rep("key", length(groups)), groups)
      }
      texts <- private$.keyTexts(unique(c("key", columns)))
      first <- texts[, "key"]
      numbers <- list()
      letters_used <- FALSE
      for (g in groups) {
        column <- columns[[g]]
        text <- texts[, column]
        if (column != "key")
          text <- ifelse(is.na(text) | !nzchar(trimws(text)), first, text)
        values <- stats::setNames(rep(NA_real_, length(items)), items)
        bad <- character()
        bad_items <- character()
        for (item in items) {
          value <- private$.keyNumber(text[[item]])
          if (is.null(value)) {
            bad_items <- c(bad_items, item)
            bad <- c(bad, sprintf("%s (‘%s’)", item, trimws(text[[item]])))
          } else {
            values[[item]] <- value
            if (!is.na(text[[item]]) && grepl("^[[:space:]]*[A-Za-z][[:space:]]*$", text[[item]]))
              letters_used <- TRUE
          }
        }
        where <- sprintf(" (the column of the group ‘%s’)", g)
        if (length(bad) > 0)
          return(list(problem = sprintf(
            "The scoring key cannot be used: the correct answer of %s is neither a number nor a letter%s.", private$.listItems(bad), where)))
        empty <- items[is.na(values) & !(items %in% bad_items)]
        if (length(empty) > 0)
          return(list(problem = sprintf(
            "The scoring key cannot be used: there is no correct answer for %s%s. Fill in the table \"Scoring key\".",
            private$.listItems(empty), where)))
        numbers[[g]] <- values
      }

      data <- private$.rawData()
      if (nrow(data) == 0L) {
        keys <- lapply(numbers, unname)
        return(list(key = keys[[1L]], keys = keys, perGroup = length(unique(keys)) > 1L, letters = letters_used))
      }
      grp  <- as.character(private$.groupVector())
      cats <- lapply(seq_along(items), function(i) sort(unique(data[!is.na(data[, i]), i])))
      few  <- if (private$.nested()) items[lengths(cats) < 3] else character()
      if (length(few) > 0)
        return(list(problem = sprintf(
          paste0("Nested logistic models need at least three response categories for every item, ",
                 "the correct answer and two or more incorrect ones. %s %s fewer."),
          private$.listItems(few), if (length(few) == 1) "has" else "have")))
      keys <- list()
      for (g in groups) {
        key <- unname(numbers[[g]])
        rows <- which(grp == g)
        in_group <- lapply(seq_along(items), function(i) sort(unique(data[rows, i][!is.na(data[rows, i])])))
        absent <- items[!vapply(seq_along(items), function(i) key[i] %in% cats[[i]], TRUE)]
        if (length(absent) > 0)
          return(list(problem = sprintf(
            paste0("The scoring key cannot be used: the correct answer of %s is not one of the responses ",
                   "to the item (the answers are the codes of the responses in the data; letters are ",
                   "A = 1, B = 2, ...) (the column of the group ‘%s’)."),
            private$.listItems(absent), g)))
        none <- items[!vapply(seq_along(items), function(i) key[i] %in% in_group[[i]], TRUE)]
        if (length(none) > 0)
          return(list(problem = sprintf(
            "The scoring key cannot be used: nobody in the group ‘%s’ gave the correct answer of %s.", g, private$.listItems(none))))
        keys[[g]] <- key
      }
      differ <- length(unique(keys)) > 1L
      if (differ && private$.nested() && is.null(private$.mgKeyFns()))
        return(list(problem = paste0(
          "The groups have different scoring keys, which the installed version of mirt (",
          tryCatch(as.character(utils::packageVersion("mirt")), error = function(e) "unknown"),
          ") cannot estimate (the functions of mirt that take a scoring key for each group could not be made from it",
          if (!is.null(private$.mgKeyWhy)) paste0(": ", private$.mgKeyWhy), "). ",
          "Use the same scoring key for all the groups.")))
      list(key = keys[[1L]], keys = keys, perGroup = differ, letters = letters_used)
    },

    .scoringKey = function() {
      key <- private$.scoringKeySingle()
      g <- private$.gview
      if (!is.null(key) && is.null(key$problem) && !is.null(key$keys) && !is.null(g) && g %in% names(key$keys))
        key$key <- key$keys[[g]]
      key
    },

    .nnProblem = function() {
      problem <- private$.nnProblemSingle()
      if (!is.null(problem) || is.na(private$.nnBase()))
        return(problem)
      key <- tryCatch(private$.keyResult(), error = function(e) NULL)
      if (!is.null(key) && is.null(key$problem) && isTRUE(key$perGroup) && grepl("NRM$", private$.nnType()))
        return("The tests are not available when the groups have different scoring keys.")
      NULL
    },

    .keyFor = function(itemtype) {
      if (!grepl("NRM$", itemtype))
        return(list())
      key <- private$.keyResult()
      if (is.null(key) || !is.null(key$problem) || is.null(key$key))
        return(list())
      list(key = if (isTRUE(key$perGroup)) key$keys else key$key)
    },

    .keyForGroup = function(group) {
      key <- private$.keyResult()
      if (is.null(key))
        key <- tryCatch(private$.stateOf(private$.res()$modelState)$scoringKey, error = function(e) NULL)
      if (is.null(key) || !is.null(key$problem) || is.null(key$key))
        return(list())
      list(key = if (!is.null(key$keys) && group %in% names(key$keys)) key$keys[[group]] else key$key)
    },

    .mirtKey = function() {
      key <- private$.scoringKey()
      if (is.null(key) || !is.null(key$problem))
        return(list())
      if (isTRUE(key$perGroup) && is.null(private$.gview))
        return(list(key = key$keys))
      list(key = key$key)
    },

    .keySignature = function() {
      if (!private$.keyed())
        return("-")
      key <- tryCatch(private$.keyResult(), error = function(e) NULL)
      if (is.null(key) || !is.null(key$problem) || !isTRUE(key$perGroup))
        return(private$.keySignatureSingle())
      items <- private$.asChr(self$options$items)
      text <- vapply(names(key$keys), function(g) paste0(g, ":", paste(items, key$keys[[g]], sep = "=", collapse = "/")), "")
      paste("key", private$.hashText(paste(text, collapse = ";")))
    },

    .scoredData = function() {
      key <- tryCatch(private$.keyResult(), error = function(e) NULL)
      if (is.null(key) || !is.null(key$problem) || is.null(key$key))
        return(NULL)
      if (!isTRUE(key$perGroup))
        return(private$.scoredDataSingle())
      key <- key$keys
      data <- private$.rawData()
      grp  <- as.character(private$.groupVector())
      scored <- tryCatch({
        out <- matrix(NA_real_, nrow(data), ncol(data))
        for (g in names(key)) {
          rows <- which(grp == g)
          if (length(rows) > 0)
            out[rows, ] <- as.matrix(mirt::key2binary(data[rows, , drop = FALSE], key[[g]]))
        }
        out
      }, error = function(e) NULL)
      if (is.null(scored))
        return(NULL)
      storage.mode(scored) <- "numeric"
      colnames(scored) <- colnames(data)
      scored
    },

    .mgKeyCache = NULL,

    .mgKeyWhy = NULL,

    .mgKeyFns = function() {
      if (is.null(private$.mgKeyCache))
        private$.mgKeyCache <- list(fns = tryCatch(private$.makeMgKeyFns(), error = function(e) {
          private$.mgKeyWhy <- paste("error:", conditionMessage(e))
          NULL
        }))
      private$.mgKeyCache$fns
    },

    .makeMgKeyFns = function() {
      ns <- asNamespace("mirt")
      est <- get("ESTIMATION", ns)
      mg  <- get("multipleGroup", ns)
      if (!all(c("key", "group", "itemtype") %in% names(formals(est)))) {
        private$.mgKeyWhy <- "ESTIMATION() has no arguments key, group and itemtype"
        return(NULL)
      }
      is_remap <- function(e)
        is.call(e) && length(e) == 3L && identical(e[[1L]], quote(`<-`)) && identical(e[[2L]], quote(data)) &&
          is.call(e[[3L]]) && identical(e[[3L]][[1L]], quote(remap.distance))
      q_cond1 <- quote(length(unique(Data$model$x[, "OptionalGroups"])) > 1)
      q_cond2 <- quote(is.null(itemtypefull) && length(unique(Data$model$x[, "OptionalGroups"])) == 1)
      q_group <- quote(Data$groupNames[g])
      q_full  <- quote(itemtypefull[g, ])
      patch <- function(mode) {
        hits <- c(recode = 0L, cond1 = 0L, cond2 = 0L, prep = 0L, internals = 0L)
        walk <- function(e) {
          if (!is.call(e))
            return(e)
          if (is_remap(e)) {
            hits[["recode"]] <<- hits[["recode"]] + 1L
            return(call("{", quote(.keys <- .mgKeyRecode(.keys, data)), e))
          }
          if (mode == "optional" && identical(e, q_cond1)) {
            hits[["cond1"]] <<- hits[["cond1"]] + 1L
            return(call("||", call("(", e), quote(.perGroupKey)))
          }
          if (mode == "optional" && identical(e, q_cond2)) {
            hits[["cond2"]] <<- hits[["cond2"]] + 1L
            return(call("&&", e, quote(!.perGroupKey)))
          }
          parts <- as.list(e)
          nm <- names(parts)
          if (identical(parts[[1L]], quote(PrepData)) && !is.null(nm) && "key" %in% nm) {
            found <- if (mode == "optional") "groupName" %in% nm && identical(parts[[match("groupName", nm)]], q_group)
                     else "itemtype" %in% nm && identical(parts[[match("itemtype", nm)]], q_full)
            if (isTRUE(found)) {
              hits[["prep"]] <<- hits[["prep"]] + 1L
              parts[[match("key", nm)]] <- quote(if (is.null(.keys)) key else .keys[[g]])
            }
          }
          if (identical(parts[[1L]], quote(list)) && !is.null(nm) && all(c("collectLL", "key") %in% nm)) {
            hits[["internals"]] <<- hits[["internals"]] + 1L
            parts <- c(parts, list(keys = quote(.keys)))
          }
          for (i in seq_along(parts))
            if (!identical(parts[[i]], quote(expr = )))
              parts[i] <- list(walk(parts[[i]]))
          as.call(parts)
        }
        list(body = walk(body(est)), hits = unname(hits))
      }
      expected <- list(optional = c(1L, 1L, 1L, 2L, 1L), matrix = c(1L, 0L, 0L, 1L, 1L))
      mode <- NULL
      found <- character()
      for (m in c("optional", "matrix")) {
        pm <- patch(m)
        if (identical(pm$hits, expected[[m]])) {
          mode <- m
          break
        }
        found <- c(found, paste0(m, ": ", paste(pm$hits, collapse = ","), " of ", paste(expected[[m]], collapse = ",")))
      }
      if (is.null(mode)) {
        private$.mgKeyWhy <- paste("the code of ESTIMATION() is not as expected (pieces found:", paste(found, collapse = "; "), ")")
        return(NULL)
      }
      body_new <- pm$body
      top <- quote({
        .keys <- NULL
        if (is.list(key)) {
          .keys <- key
          .lev <- levels(factor(group))
          if (!is.null(names(.keys)) && all(.lev %in% names(.keys)))
            .keys <- .keys[.lev]
          if (length(.keys) != length(.lev))
            stop("The scoring key must be given for each group.", call. = FALSE)
          key <- .keys[[1L]]
        }
        .perGroupKey <- length(.keys) > 1L && length(unique(.keys)) > 1L
      })
      if (mode == "matrix") {
        top <- as.call(c(as.list(top), list(quote(
          if (.perGroupKey && !is.null(itemtype) && !is.matrix(itemtype))
            itemtype <- matrix(itemtype, nrow = length(.lev), ncol = length(itemtype), byrow = TRUE)))))
      }
      new_est <- est
      body(new_est) <- as.call(c(as.list(body_new)[1L], as.list(top)[-1L], as.list(body_new)[-1L]))
      recode <- function(keys, data) {
        if (is.null(keys))
          return(keys)
        lapply(keys, function(key) {
          sapply(seq_along(key), function(ind, data, key) {
            if (is.na(key[ind]))
              return(NA)
            s <- sort(unique(data[, ind]))
            se <- min(s, na.rm = TRUE):(length(s) + min(s) - 1L)
            ret <- se[s == key[ind]]
            if (!length(ret))
              ret <- NA
            ret
          }, data = data, key = key)
        })
      }
      env <- new.env(parent = ns)
      environment(recode) <- env
      assign(".mgKeyRecode", recode, envir = env)
      environment(new_est) <- env
      new_mg <- mg
      environment(new_mg) <- env
      assign("ESTIMATION", new_est, envir = env)
      assign("multipleGroup", new_mg, envir = env)
      list(multipleGroup = new_mg, ESTIMATION = new_est, env = env, mode = mode)
    },

    .multipleGroupFun = function(key = NULL) {
      if (is.list(key)) {
        fns <- private$.mgKeyFns()
        if (!is.null(fns))
          return(fns$multipleGroup)
      }
      mirt::multipleGroup
    },

    .maxRun = function() {
      x <- suppressWarnings(as.numeric(as.character(self$options$max_run)))
      if (length(x) != 1 || is.na(x) || x < 1) Inf else floor(x)
    },

    .nruns = function() {
      n <- suppressWarnings(as.integer(self$options$nruns))
      if (length(n) != 1 || is.na(n) || n < 1) 1L else n
    },

    .difSelected = function(name) {
      intersect(private$.asChr(self$options[[name]]), private$.asChr(self$options$items))
    },

    .difRules = c("AIC", "SABIC", "HQ", "BIC", "lrt_p", "wald_p"),

    .difPlan = function() {
      opts <- self$options
      items <- private$.asChr(opts$items)
      tested <- private$.difSelected("dif_items")
      anchors <- setdiff(private$.difSelected("dif_anchors"), tested)
      dtf_anchors <- private$.difSelected("dtf_anchors")
      show_lrt <- isTRUE(opts$dif_lrt)
      show_wald <- isTRUE(opts$dif_wald)
      rule <- as.character(opts$dif_rule)
      if (length(rule) != 1 || !(rule %in% private$.difRules))
        rule <- "SABIC"
      pars <- private$.difMirtPars(opts$dif_pars)
      dif <- length(tested) > 0 && length(pars) > 0 && (show_lrt || show_wald)
      scheme <- if (identical(as.character(opts$dif_scheme), "forward")) "add" else "drop"
      engine <- if (rule == "wald_p") "wald" else "lrt"
      need_lrt <- engine == "lrt" || show_lrt
      need_wald <- engine == "wald" || show_wald
      free_start <- scheme == "add" || engine == "wald"
      a_inv <- private$.anchorInv(anchors)
      base <- if (free_start) a_inv else union(a_inv, private$.part(tested))
      inv1 <- if (length(dtf_anchors) > 0) dtf_anchors else a_inv
      second <- dif && length(dtf_anchors) == 0
      inv2 <- if (second) union(a_inv, private$.part(tested)) else NULL
      sequential <- isTRUE(opts$dif_seq) && private$.maxRun() > 1
      notes <- character()
      if (dif && length(anchors) == 0) {
        chosen <- private$.difSelected("dif_anchors")
        dtf_remark <- if (length(dtf_anchors) > 0) " (the anchor items of Differential Test Functioning do not count here)." else "."
        lead <- if (length(chosen) > 0)
          "All the items in \"Anchor items\" of Differential Item Functioning are also in \"Items to test DIF on\" and are tested, so there is no fixed anchor item: "
        else "No anchor items are selected in Differential Item Functioning: "
        if (free_start) {
          notes <- c(notes, paste0(lead,
            "without anchor items the groups are not on a common scale and a difference between the groups in the latent trait cannot be told ",
            "from DIF. Select anchor items in \"Anchor items\" of Differential Item Functioning that are not items to test", dtf_remark))
        } else {
          notes <- c(notes, paste0(lead,
            "the search starts from the model with all the items to test equal across the groups, so the groups are linked through those items. ",
            "This works when most of the items have no DIF; with many items with DIF the link and the ",
            "results are distorted. If some items are known to have no DIF, select them in \"Anchor items\" of Differential Item Functioning ",
            "(they must not be items to test", if (length(dtf_anchors) > 0) "; the anchor items of Differential Test Functioning do not count here" else "", ")."))
        }
      }
      cut <- if (isTRUE(opts$dif_cutoff_on)) suppressWarnings(as.numeric(opts$dif_cutoff)) else 0.05
      if (length(cut) != 1 || is.na(cut))
        cut <- 0.05
      list(dif = dif, linked = dif || length(inv1) > 0, tested = tested, anchors = anchors, anchors_inv = a_inv, dtf_anchors = dtf_anchors, pars = pars,
           lrt = show_lrt, wald = show_wald, need_lrt = need_lrt, need_wald = need_wald, rule = rule, scheme = scheme,
           seq = isTRUE(opts$dif_seq), sequential = sequential, third = second && sequential, engine = engine, base = base, inv1 = inv1,
           inv2 = inv2, second = second, problem = NULL,
           cutoff = cut, padj = private$.pAdjust(opts$dif_padj), maxrun = private$.maxRun(), notes = notes)
    },

    .mainInv = function() {
      state <- tryCatch(private$.stateOf(private$.res()$modelState), error = function(e) NULL)
      if (!is.null(state$inv)) state$inv else private$.difPlan()$inv1
    },

    .partMark = "\001",

    .difMirtPars = function(x) {
      x <- private$.asChr(x)
      if (identical(private$.mirtType(), "gpcmIRT")) sub("^d([0-9]+)$", "b\\1", x) else x
    },

    .anchorMark = "\002",

    .part = function(items) if (length(items) > 0) paste0(private$.partMark, items) else character(),

    .difAllPars = c("a1", "d", "g", "u", "logS", paste0("d", 1:9), "b1", paste0("ak", 1:8), paste0("t", 1:9), "c", "eta1",
                    paste0("log_lambda", 1:9), paste0("log_rho", 1:9)),

    .anchorInv = function(items) {
      if (length(items) == 0)
        return(character())
      if (all(private$.difAllPars %in% private$.asChr(self$options$dif_anchor_pars)))
        return(items)
      paste0(private$.anchorMark, items)
    },

    .invSplit = function(inv) {
      inv <- as.character(inv)
      p <- startsWith(inv, private$.partMark)
      a <- startsWith(inv, private$.anchorMark)
      list(full = inv[!p & !a], part = substring(inv[p], nchar(private$.partMark) + 1L),
           apart = substring(inv[a], nchar(private$.anchorMark) + 1L))
    },

    .partWant = NULL,

    .partConstrain = function(sv, part, want = if (!is.null(private$.partWant)) private$.partWant else private$.difMirtPars(self$options$dif_pars)) {
      out <- list()
      if (!is.data.frame(sv))
        return(out)
      for (it in part) {
        have <- unique(sv$name[sv$item == it & sv$est])
        for (nm in intersect(want, have)) {
          pn <- sv$parnum[sv$item == it & sv$name == nm]
          if (length(pn) > 1L)
            out[[length(out) + 1L]] <- pn
        }
      }
      out
    },

    .partPars = function(model, item, want = private$.difMirtPars(self$options$dif_pars)) {
      sv <- tryCatch(mirt::mod2values(model), error = function(e) NULL)
      if (!is.data.frame(sv))
        return(character())
      intersect(want, unique(sv$name[sv$item == item & sv$est]))
    },

    .invList = function(inv, model = NULL) {
      if (!any(startsWith(as.character(inv), private$.anchorMark)))
        return(if (length(inv) == 0) "none" else paste(inv, collapse = ", "))
      private$.invText(inv, model)
    },

    .invText = function(inv, model = NULL) {
      sp <- private$.invSplit(inv)
      what <- character()
      if (length(sp$full) > 0)
        what <- c(what, sprintf("all the parameters of %s", paste(sp$full, collapse = ", ")))
      if (length(sp$part) > 0) {
        ps <- lapply(sp$part, function(i) if (is.null(model)) private$.difMirtPars(self$options$dif_pars) else private$.partPars(model, i))
        names(ps) <- sp$part
        ps <- ps[vapply(ps, length, 0L) > 0L]
        if (length(ps) > 0) {
          same <- all(vapply(ps, function(x) identical(x, ps[[1]]), TRUE))
          what <- c(what, if (same) sprintf("%s of %s", paste(ps[[1]], collapse = ", "), paste(names(ps), collapse = ", "))
                          else paste(sprintf("%s of %s", vapply(ps, paste, "", collapse = ", "), names(ps)), collapse = "; "))
        }
      }
      if (length(sp$apart) > 0) {
        want <- private$.difMirtPars(self$options$dif_anchor_pars)
        ps <- lapply(sp$apart, function(i) if (is.null(model)) want else private$.partPars(model, i, want))
        names(ps) <- sp$apart
        ps <- ps[vapply(ps, length, 0L) > 0L]
        if (length(ps) > 0) {
          same <- all(vapply(ps, function(x) identical(x, ps[[1]]), TRUE))
          what <- c(what, if (same) sprintf("%s of %s", paste(ps[[1]], collapse = ", "), paste(names(ps), collapse = ", "))
                          else paste(sprintf("%s of %s", vapply(ps, paste, "", collapse = ", "), names(ps)), collapse = "; "))
        }
      }
      if (length(what) == 0) "none" else paste(what, collapse = "; ")
    },

    .coefInv = function() {
      state <- tryCatch(private$.stateOf(private$.res()$modelState), error = function(e) NULL)
      switch(private$.coefName,
             CoefsC = if (!is.null(state$inv2)) state$inv2 else private$.difPlan()$inv2,
             CoefsA = state$inv3,
             private$.mainInv())
    },

    .fitModel = function(itemtype, pars = NULL, model = 1, data = private$.modelData(), null = TRUE, more = 1,
                         customK = NULL, inv = private$.mainInv(), se = FALSE, extra = list(),
                         free = c("free_means", "free_var")) {
      sp <- private$.invSplit(inv)
      technical <- private$.technical()
      if (more != 1 && !is.null(technical$NCYCLES))
        technical$NCYCLES <- ceiling(technical$NCYCLES * more)
      args <- list(data,
                   model = model,
                   group = private$.groupVector(),
                   itemtype = itemtype,
                   invariance = "",
                   calcNull = null,
                   method = self$options$estimator,
                   dentype = private$.dentype(),
                   technical = technical,
                   nruns = private$.nruns(),
                   return_max = TRUE,
                   verbose = FALSE)
      if (isTRUE(se))
        args <- c(args, list(SE = TRUE, SE.type = self$options$se_type))
      private$.lastFitError <- NULL
      args <- c(args, private$.tolArgs(), private$.optimArgs(), private$.keyFor(itemtype), extra)
      if (!is.null(pars))
        args$pars <- pars
      constrain <- list()
      if ((length(sp$part) > 0 || length(sp$apart) > 0) && is.null(pars)) {
        vargs <- args
        vargs$pars <- "values"
        vargs$calcNull <- FALSE
        sv <- tryCatch(suppressWarnings(suppressMessages(do.call(private$.multipleGroupFun(vargs$key), vargs))), error = function(e) NULL)
        constrain <- c(private$.partConstrain(sv, sp$part),
                       private$.partConstrain(sv, sp$apart, private$.difMirtPars(self$options$dif_anchor_pars)))
      }
      if (length(sp$full) > 0 || length(constrain) > 0)
        args$invariance <- c(sp$full, free)
      if (length(constrain) > 0)
        args$constrain <- constrain
      tryCatch({
        suppressWarnings(suppressMessages(do.call(private$.multipleGroupFun(args$key), args)))
      }, error = function(e) {
        private$.lastFitError <- conditionMessage(e)
        return(NULL)
      })
    },

    .groupProblem = function() {
      f <- private$.groupRaw()
      if (is.null(f))
        return("Choose a grouping variable in \"Group\".")
      lv <- levels(f)
      if (length(lv) < 2)
        return(if (!is.null(private$.groupSelectProblem())) private$.groupSelectProblem()
               else "The grouping variable has fewer than two groups.")
      data <- private$.modelData()
      have <- rowSums(!is.na(data)) > 0
      n <- table(factor(as.character(f)[have], levels = lv))
      few <- names(n)[n < 2]
      if (length(few) > 0)
        return(sprintf("The group %s has fewer than two persons with responses.", paste(few, collapse = ", ")))
      density <- private$.densityOption()
      if (identical(density, "Davidian") && isTRUE(private$.difPlan()$linked))
        return(paste0("mirt cannot estimate the means and variances of the groups together with a Davidian curve density ",
                      "(multipleGroup() does not support it), which the models with anchor items need. Choose another latent trait density, ",
                      "or leave the anchor items and the items to test out."))
      NULL
    },

    .getModel = function() {
      holder <- private$.res()$modelState
      cached <- private$.stateOf(holder)
      if (!is.null(cached))
        return(cached)
      private$.modelRefitted <- TRUE
      invalid <- function(text) {
        value <- list(status = "invalid", model = NULL, message = text)
        holder$setState(private$.packModels(value))
        value
      }
      if (private$.nested() || private$.binaryScoring()) {
        key <- if (private$.nested()) private$.scoringKey() else private$.keyResult()
        if (!is.null(key$problem))
          return(invalid(key$problem))
      }
      variant <- private$.variant()
      if (!is.na(variant)) {
        why <- private$.variantProblem(variant)
        if (!is.null(why))
          return(invalid(why))
      }
      problem <- private$.groupProblem()
      if (!is.null(problem))
        return(invalid(problem))
      plan <- private$.difPlan()
      if (!is.null(plan$problem))
        return(invalid(plan$problem))

      fitted <- private$.fitModel(private$.mirtType(), model = private$.mirtModel(), inv = plan$inv1)
      status <- "ok"
      if (is.null(fitted)) {
        status <- "error"
      } else {
        converged <- tryCatch(mirt::extract.mirt(fitted, "converged"), error = function(e) TRUE)
        if (!isTRUE(converged))
          status <- "noconv"
      }
      value <- list(status = status, model = if (identical(status, "ok")) fitted else NULL,
                    mirtType = private$.fitKey(), inv = plan$inv1)
      if (identical(status, "ok") && plan$dif) {
        dif <- tryCatch(private$.difRun(plan, list(inv = plan$inv1, fit = fitted)), error = function(e) list(error = conditionMessage(e)))
        value$dif <- dif
        if (plan$second && is.null(dif$error)) {
          if (!is.null(dif$model2)) {
            value$model2 <- dif$model2
            value$inv2 <- dif$inv2
          }
          if (plan$third && !is.null(dif$model3)) {
            value$model3 <- dif$model3
            value$inv3 <- dif$inv3
          }
        }
      }
      holder$setState(private$.packModels(value))
      value
    },

    .difFunction = function() {
      original <- mirt::DIF
      hits <- 0L
      bad <- quote(itemnames[j])
      good <- quote(itemnames[items2test[j]])
      walk <- function(e) {
        if (!is.call(e))
          return(e)
        if (identical(e, bad)) {
          hits <<- hits + 1L
          return(good)
        }
        parts <- as.list(e)
        for (i in seq_along(parts))
          if (!identical(parts[[i]], quote(expr = )))
            parts[i] <- list(walk(parts[[i]]))
        as.call(parts)
      }
      fixed <- tryCatch({
        f <- original
        body(f) <- walk(body(original))
        f
      }, error = function(e) NULL)
      f <- if (is.null(fixed) || hits != 1L) original else fixed
      key <- private$.keyFor(private$.mirtType())$key
      if (is.list(key) && !is.null(private$.mgKeyFns()))
        environment(f) <- private$.mgKeyFns()$env
      f
    },

    .difRun = function(plan, seed) {
      items <- private$.asChr(self$options$items)
      tested <- plan$tested
      anchors <- plan$anchors_inv
      type <- private$.mirtType()
      notes <- plan$notes
      cache <- list()
      cache_key <- function(inv) paste0("[", paste(sort(unique(inv)), collapse = "|"), "]")
      cache[[cache_key(seed$inv)]] <- list(fit = seed$fit)
      fits <- function(inv, se = FALSE) {
        inv <- sort(unique(inv))
        key <- cache_key(inv)
        if (!se && !is.null(cache[[paste0(key, "#se")]]))
          return(cache[[paste0(key, "#se")]]$fit)
        name <- paste0(key, if (se) "#se" else "")
        if (!is.null(cache[[name]]))
          return(cache[[name]]$fit)
        fit <- private$.fitModel(type, model = private$.mirtModel(), inv = inv, se = se)
        cache[[name]] <<- list(fit = fit)
        fit
      }
      start_inv <- if (plan$scheme == "add") anchors else union(anchors, private$.part(tested))
      base <- fits(start_inv)
      if (is.null(base))
        stop("the model that the search starts from could not be estimated", call. = FALSE)
      values <- mirt::mod2values(base)
      first <- values$group == values$group[1]
      in_model <- tryCatch(colnames(coef(base, simplify = TRUE)[[1]]$items), error = function(e) unique(values$name))
      pars_used <- intersect(plan$pars, in_model)
      has <- vapply(tested, function(item) length(intersect(pars_used, unique(values$name[first & values$item == item & values$est]))) > 0, TRUE)
      untested <- tested[!has]
      testable <- tested[has]
      idx <- match(testable, items)
      extra <- c(list(dentype = private$.dentype(), method = self$options$estimator, technical = private$.technical(),
                      nruns = private$.nruns(), return_max = TRUE), private$.keyFor(type))
      dif_fun <- private$.difFunction()
      call_dif <- function(model, scheme, wald, ...) {
        tryCatch(suppressWarnings(suppressMessages(do.call(dif_fun, c(
          list(model, which.par = pars_used, scheme = scheme, items2test = idx, Wald = wald, p.adjust = plan$padj, simplify = TRUE, verbose = FALSE),
          list(...), extra)))), error = function(e) e)
      }
      why <- function(res) sub("[[:space:]]+$", "", conditionMessage(res))
      table_rows <- function(res, test) {
        res <- as.data.frame(res)
        rows <- list()
        for (item in rownames(res)) {
          r <- res[item, , drop = FALSE]
          get <- function(nm) if (nm %in% names(r)) r[[nm]] else NA_real_
          rows[[length(rows) + 1L]] <- list(item = item, test = test, stat = if (test == "W") get("W") else get("X2"), df = get("df"),
            p = get("p"), adjp = if ("adj_p" %in% names(r)) get("adj_p") else get("p"),
            AIC = get("AIC"), SABIC = get("SABIC"), HQ = get("HQ"), BIC = get("BIC"))
        }
        rows[order(match(vapply(rows, function(x) x$item, ""), tested))]
      }
      valid <- function(res, cols) !inherits(res, "error") && is.data.frame(res) && (nrow(res) == 0 || all(cols %in% names(res)))

      rows <- list()
      flagged <- character()
      if (!plan$sequential) {
        if (plan$lrt && length(idx) > 0) {
          res <- call_dif(base, plan$scheme, FALSE)
          if (valid(res, c("X2", "df", "p")) && nrow(res) > 0)
            rows <- c(rows, table_rows(res, "LRT"))
          else
            notes <- union(notes, sprintf("The likelihood ratio test could not be computed%s.",
                                          if (inherits(res, "error")) paste0(" (mirt: ", why(res), ")") else ""))
        }
        if (plan$wald && length(idx) > 0) {
          wmodel <- fits(anchors, se = TRUE)
          res <- if (is.null(wmodel)) simpleError("the model with the standard errors could not be estimated")
                 else call_dif(wmodel, "add", TRUE)
          if (valid(res, c("W", "df", "p")) && nrow(res) > 0)
            rows <- c(rows, table_rows(res, "W"))
          else
            notes <- union(notes, sprintf("The Wald test could not be computed%s.",
                                          if (inherits(res, "error")) paste0(" (mirt: ", why(res), ")") else ""))
        }
      } else if (length(idx) > 0) {
        wald <- identical(plan$rule, "wald_p")
        seq_stat <- if (plan$rule %in% c("lrt_p", "wald_p")) plan$cutoff else plan$rule
        model <- if (wald) fits(if (plan$scheme == "add") anchors else start_inv, se = TRUE) else base
        if (is.null(model))
          stop("the model with the standard errors could not be estimated", call. = FALSE)
        res <- call_dif(model, paste0(plan$scheme, "_sequential"), wald, seq_stat = seq_stat, max_run = plan$maxrun)
        if (inherits(res, "error"))
          stop(why(res), call. = FALSE)
        res <- as.data.frame(res)
        flagged <- rownames(res)
        rows <- table_rows(res, if (wald) "W" else "LRT")
      }
      if (identical(private$.variant(), "rsm") && plan$scheme == "add")
        notes <- union(notes, "mirt's forward (\"add\") test returns no difference for the rating scale model (a known problem of mirt): use Backward testing for this model.")

      sequential <- plan$sequential
      spec_inv <- union(anchors, private$.part(tested))
      spec <- fits(spec_inv, se = FALSE)
      if (is.null(spec))
        notes <- union(notes, "The model with the items to test equal across the groups could not be estimated, so its table of item parameters is not shown.")
      final_inv <- if (sequential) union(anchors, private$.part(setdiff(tested, flagged))) else spec_inv
      final <- if (sequential) fits(final_inv, se = FALSE) else spec
      if (sequential && is.null(final))
        notes <- union(notes, "The model that the sequential testing ended with could not be estimated, so its table of item parameters is not shown.")
      if (length(untested) > 0)
        notes <- union(notes, sprintf("None of the selected parameters belongs to %s, so the item was not tested.", paste(untested, collapse = ", ")))
      list(rows = rows, flagged = flagged, tested = tested, model2 = spec, inv2 = spec_inv, model3 = if (sequential) final else NULL,
           inv3 = final_inv, notes = notes, rule = plan$rule, scheme = plan$scheme, seq = sequential, changed = !setequal(spec_inv, final_inv))
    },

    .difFill = function(fit) {
      res <- private$.res()
      table <- res$DIFTable
      dif <- fit$dif
      plan <- private$.difPlan()
      show <- plan$dif && !is.null(dif) && is.null(dif$error)
      if (!plan$dif)
        return()
      if (!is.null(dif) && !is.null(dif$error)) {
        table$setNote("error", paste0("The search for DIF failed (mirt: ", dif$error, ")."))
        for (i in seq_len(max(6L, length(plan$notes))))
          table$setNote(paste0("n", i), if (i <= length(plan$notes)) plan$notes[i] else NULL)
        return()
      }
      if (!show || (table$rowCount > 0 && table$isFilled()))
        return()
      keys <- as.character(unlist(table$rowKeys))
      for (row in dif$rows) {
        key <- paste0(row$item, "|", row$test)
        values <- private$.tidyValues(list(stat = row$stat, df = row$df, p = row$p, adjp = row$adjp, AIC = row$AIC, SABIC = row$SABIC,
                                           HQ = row$HQ, BIC = row$BIC))
        values$item <- row$item
        values$test <- row$test
        if (key %in% keys)
          table$setRow(rowKey = key, values = values)
        else
          table$addRow(rowKey = key, values = values)
      }
      list_items <- function(x) if (length(x) == 0) "none" else paste(x, collapse = ", ")
      if (isTRUE(dif$seq)) {
      } else {
      }
      table$setNote("wald", NULL)
      for (i in seq_len(max(6L, length(dif$notes))))
        table$setNote(paste0("n", i), if (i <= length(dif$notes)) dif$notes[i] else NULL)
    },

    .difRows = function() {
      plan <- private$.difPlan()
      rows <- character()
      if (!plan$dif || plan$sequential)
        return(rows)
      for (item in plan$tested) {
        if (plan$lrt) rows <- c(rows, paste0(item, "|LRT"))
        if (plan$wald) rows <- c(rows, paste0(item, "|W"))
      }
      rows
    },

    .difDeclare = function() {
      table <- private$.res()$DIFTable
      plan <- private$.difPlan()
      if (!plan$dif)
        return()
      for (key in private$.difRows()) {
        parts <- strsplit(key, "|", fixed = TRUE)[[1]]
        table$addRow(rowKey = key, values = list(item = parts[1], test = parts[2]))
      }
    },

    .syncCoefRows = function(item_names, with_ci) {
      table <- private$.coefsEl()
      groups <- private$.groupLevels()
      want <- character()
      for (item in item_names)
        for (g in groups) {
          key <- private$.gKey(item, g)
          want <- c(want, key, if (with_ci) private$.coefCIRowKey(key))
        }
      if (identical(as.character(unlist(table$rowKeys)), want))
        return()
      table$deleteRows()
      for (item in item_names)
        for (g in groups) {
          key <- private$.gKey(item, g)
          table$addRow(rowKey = key, values = list(item = item, group = g))
          if (with_ci)
            table$addRow(rowKey = private$.coefCIRowKey(key), values = list(item = item, group = g))
        }
    },

    .fillCoefs = function(fitted_model, compute = FALSE) {
      if (private$.coefsDone)
        return()
      done <- TRUE
      seen <- 0L
      private$.eachGroup(function(g, gm) {
        if (is.null(gm)) {
          done <<- FALSE
          return()
        }
        seen <<- seen + 1L
        private$.coefsDone <- FALSE
        private$.fillCoefsOne(gm, compute, fitted_model)
        done <<- done && private$.coefsDone
      }, model = fitted_model)
      private$.coefsDone <- done && seen > 0L
    },

    .hasCILimits = function(model) {
      cl <- tryCatch(
        mirt::coef(model, simplify = FALSE, IRTpars = private$.useIRTpars(), CI = 0.95),
        error = function(e) NULL)
      if (is.null(cl))
        return(FALSE)
      any(unlist(lapply(cl, function(group) lapply(group[setdiff(names(group), "GroupPars")], function(x)
        is.matrix(x) && nrow(x) == 3 && any(!is.na(x[2:3, ]))))))
    },

    .fitSEModel = function(fitted_model) {
      inv <- private$.coefInv()
      fit <- function(...) private$.fitModel(private$.mirtType(), model = private$.mirtModel(), inv = inv, null = FALSE, se = TRUE, ...)
      if (!private$.dentype() %in% c("EH", "EHW")) {
        se_model <- fit(pars = mirt::mod2values(fitted_model), extra = list(TOL = NaN))
        if (!is.null(se_model))
          return(if (private$.hasCILimits(se_model)) private$.slimModel(se_model) else NULL)
      }
      se_model <- fit()
      if (!is.null(se_model) && private$.hasCILimits(se_model)) private$.slimModel(se_model) else NULL
    },

    .fillCoefsAs = function(name, model, compute = FALSE) {
      if (is.null(model))
        return()
      flag <- if (name == "CoefsC") ".coefsDoneC" else ".coefsDoneA"
      keep_name <- private$.coefName
      keep_done <- private$.coefsDone
      private$.coefName <- name
      private$.coefsDone <- private[[flag]]
      on.exit({
        private[[flag]] <- private$.coefsDone
        private$.coefName <- keep_name
        private$.coefsDone <- keep_done
      }, add = TRUE)
      private$.fillCoefs(model, compute = compute)
    },

    .fillCoefsExtra = function(state, compute = FALSE) {
      plan <- private$.difPlan()
      if (!isTRUE(plan$second) || is.null(state))
        return()
      private$.fillCoefsAs("CoefsC", state$model2, compute)
      if (isTRUE(plan$third)) {
        private$.fillCoefsAs("CoefsA", state$model3, compute)
        private$.fillFlagColumn(state)
      }
    },

    .fillFlagColumn = function(state) {
      table <- private$.res()$CoefsA
      dif <- state$dif
      if (is.null(state$model3) || is.null(dif) || !is.null(dif$error))
        return()
      if (is.null(table$columns[["flag"]]))
        table$addColumn(name = "flag", title = "Flagged as DIF", type = "text")
      keys <- as.character(unlist(table$rowKeys))
      anchors <- private$.difPlan()$anchors
      for (item in private$.asChr(self$options$items)) {
        value <- if (item %in% dif$tested) (if (item %in% dif$flagged) "Yes" else "No") else if (item %in% anchors) "Anchor" else "Not tested"
        for (g in private$.groupLevels()) {
          key <- private$.gKey(item, g)
          for (k in c(key, private$.coefCIRowKey(key)))
            if (k %in% keys)
              table$setRow(rowKey = k, values = list(flag = value))
        }
      }
    },

    .fillCoefsExtraFromCache = function() {
      state <- private$.stateOf(private$.res()$modelState)
      if (private$.itemsReady() && !is.null(state) && identical(state$status, "ok"))
        private$.fillCoefsExtra(state, compute = FALSE)
    },

    .fillLatentPars = function(fitted_model) {
      res <- private$.res()
      table <- res$LatentPars
      groups <- private$.groupLevels()
      if (!private$.needsValue(table, private$.gKey("mean", groups[1]), "value"))
        return()
      values <- tryCatch(mirt::mod2values(fitted_model), error = function(e) NULL)
      if (is.null(values))
        return()
      for (g in groups) {
        rows <- values$group == g & values$item == "GROUP"
        get <- function(name) {
          v <- values$value[rows & values$name == name]
          if (length(v) == 0) NA else v[1]
        }
        table$setRow(rowKey = private$.gKey("mean", g), values = private$.tidyValues(
          list(name = private$.latentLabels[["mean"]], group = g, value = get("MEAN_1"))))
        table$setRow(rowKey = private$.gKey("var", g), values = private$.tidyValues(
          list(name = private$.latentLabels[["var"]], group = g, value = get("COV_11"))))
      }
      if (length(private$.mainInv()) == 0) {
      } else {
      }
    },

    .fillLoadings = function(fitted_model) {
      table <- private$.res()$Loadings
      items <- private$.asChr(self$options$items)
      groups <- private$.groupLevels()
      if (!isTRUE(self$options$std_loadings) || isTRUE(private$.stateOf(table)$failed) || length(items) == 0)
        return()
      pending <- vapply(items, function(item) private$.needsValue(table, private$.gKey(item, groups[1]), "lambda"), logical(1))
      if (!any(pending))
        return()
      loadings <- list()
      for (i in seq_along(groups)) {
        gm <- private$.groupModel(fitted_model, i)
        l <- tryCatch({
          rot <- mirt::summary(gm, verbose = FALSE)$rotF
          values <- as.numeric(rot[, 1])
          if (length(values) != length(items) || any(!is.finite(values)))
            stop("unexpected loadings")
          stats::setNames(values, items)
        }, error = function(e) NULL)
        if (is.null(l)) {
          table$setState(list(failed = TRUE))
          private$.refreshDisplay()
          return()
        }
        loadings[[groups[i]]] <- l
      }
      for (item in items)
        for (g in groups)
          table$setRow(rowKey = private$.gKey(item, g), values = private$.tidyValues(
            list(item = item, group = g, lambda = unname(loadings[[g]][item]))))
    },

    .fillItemFit = function(fitted_model, compute = TRUE) {
      private$.eachGroup(function(g, gm) private$.fillItemFitOne(gm, compute), model = fitted_model)
    },

    .fillLocalDependence = function(fitted_model) {
      private$.eachGroup(function(g, gm) {
        if (!is.null(gm))
          private$.fillLocalDependenceOne(gm)
      }, model = fitted_model)
    },

    .effectOn = function() {
      o <- self$options
      isTRUE(o$es_sample) || isTRUE(o$es_normal) || isTRUE(o$es_dmax) || isTRUE(o$es_cohen) || isTRUE(o$es_dif)
    },

    .two = function() private$.nGroups() == 2,

    .twoModel = function() length(private$.groupNames()) == 2,

    .effectColumns = function() {
      o <- self$options
      sg <- isTRUE(o$es_signed); us <- isTRUE(o$es_unsigned)
      cols <- list()
      add <- function(name, title, super = "") cols[[length(cols) + 1]] <<- list(name = name, title = title, super = super)
      if (isTRUE(o$es_sample)) {
        if (sg) add("SIDS", "Signed", "Item difference (sample)")
        if (us) add("UIDS", "Unsigned", "Item difference (sample)")
      }
      if (isTRUE(o$es_normal)) {
        if (sg) add("SIDN", "Signed", "Item difference (normal)")
        if (us) add("UIDN", "Unsigned", "Item difference (normal)")
      }
      if (isTRUE(o$es_dmax)) add("max.D", "D-Max")
      if (isTRUE(o$es_cohen)) add("ESSD", "Cohen's d")
      cols
    },

    .difColumns = function() {
      o <- self$options
      cols <- list()
      add <- function(name, title, super) cols[[length(cols) + 1]] <<- list(name = name, title = title, super = super)
      if (isTRUE(o$es_dif)) {
        if (isTRUE(o$es_unstd)) {
          if (isTRUE(o$es_signed)) add("sDIF", "Signed", "Unstandardized DIF")
          if (isTRUE(o$es_unsigned)) add("uDIF", "Unsigned", "Unstandardized DIF")
        }
        if (isTRUE(o$es_std)) {
          if (isTRUE(o$es_signed)) add("sDIF*", "Signed", "Standardized DIF")
          if (isTRUE(o$es_unsigned)) add("uDIF*", "Unsigned", "Standardized DIF")
        }
      }
      cols
    },

    .catColumns = function() {
      o <- self$options
      cols <- list()
      if (isTRUE(o$es_signed)) cols[[length(cols) + 1]] <- list(name = "sDIF", title = "Signed DIF")
      if (isTRUE(o$es_unsigned)) cols[[length(cols) + 1]] <- list(name = "uDIF", title = "Unsigned DIF")
      cols
    },

    .catsOn = function() isTRUE(self$options$es_cats) && private$.polytomousType(),

    .dsfStep = function() switch(private$.mirtType(), graded = "d", gpcmIRT = "b", NULL),

    .dsfOn = function() isTRUE(self$options$dsf_test) && private$.groupsReady(),

    .fillDsf = function() {
      if (!private$.dsfOn())
        return()
      table <- private$.res()$DSFTable
      if (table$rowCount > 0)
        return()
      plan <- private$.difPlan()
      step <- private$.dsfStep()
      if (is.null(step) || private$.nested()) {
        table$setNote("model", "The step tests are available for the graded response model and the generalized partial credit model (discrimination-difficulty form).")
        return()
      }
      if (!plan$dif) {
        table$setNote("plan", "Select items in \"Items to test DIF on\", step parameters in \"Parameters to test\" and a test (likelihood ratio or Wald) in Testing.")
        return()
      }
      steps <- grep(paste0("^", step, "[0-9]+$"), plan$pars, value = TRUE)
      steps <- steps[order(as.integer(substring(steps, 2)))]
      cond <- setdiff(plan$pars, steps)
      if (length(steps) == 0) {
        L <- if (identical(private$.mirtType(), "gpcmIRT")) "b" else "d"
        table$setNote("plan", sprintf("Tick the step parameters (%s1, %s2, ...) in \"Parameters to test\" of Partial Invariance.", L, L))
        return()
      }
      L <- if (identical(private$.mirtType(), "gpcmIRT")) "b" else "d"
      lab <- function(x) ifelse(x == "a1", "a", sub("^[db]([0-9]+)$", paste0(L, "\\1"), x))
      items <- private$.asChr(self$options$items)
      type <- private$.mirtType()
      anchors <- plan$anchors_inv
      tested <- plan$tested
      fit <- function(want, se = FALSE) {
        private$.partWant <- want
        on.exit(private$.partWant <- NULL)
        inv <- if (length(want) > 0) union(anchors, private$.part(tested)) else anchors
        private$.fitModel(type, model = private$.mirtModel(), inv = inv, se = se)
      }
      why <- function(e) sub("[[:space:]]+$", "", conditionMessage(e))
      extra <- c(list(dentype = private$.dentype(), method = self$options$estimator, technical = private$.technical(),
                      nruns = private$.nruns(), return_max = TRUE), private$.keyFor(type))
      dif_fun <- private$.difFunction()
      notes <- character()
      rows <- list()
      run <- function(model, scheme, wald, label) {
        values <- mirt::mod2values(model)
        first <- values$group == values$group[1]
        for (s in steps) {
          has <- tested[vapply(tested, function(it) any(first & values$item == it & values$name == s & values$est), TRUE)]
          if (length(has) == 0) next
          r <- tryCatch(suppressWarnings(suppressMessages(do.call(dif_fun, c(list(model, which.par = s, scheme = scheme,
                 items2test = match(has, items), Wald = wald, p.adjust = "none", simplify = TRUE, verbose = FALSE), extra)))), error = function(e) e)
          if (inherits(r, "error")) {
            notes <<- union(notes, sprintf("The %s of %s could not be computed (mirt: %s).", if (wald) "Wald test" else "likelihood ratio test", lab(s), why(r)))
            next
          }
          r <- as.data.frame(r)
          for (it in intersect(has, rownames(r))) {
            x <- r[it, , drop = FALSE]
            get <- function(nm) if (nm %in% names(x)) as.numeric(x[[nm]]) else NA_real_
            rows[[length(rows) + 1L]] <<- list(item = it, step = s, test = label, stat = if (wald) get("W") else get("X2"), df = get("df"),
                                              p = get("p"), AIC = get("AIC"), SABIC = get("SABIC"), HQ = get("HQ"), BIC = get("BIC"))
          }
        }
      }
      if (plan$lrt) {
        base <- fit(if (plan$scheme == "add") cond else plan$pars)
        if (is.null(base)) notes <- union(notes, "The model that the likelihood ratio tests start from could not be estimated.")
        else run(base, plan$scheme, FALSE, "LRT")
      }
      if (plan$wald) {
        wm <- fit(cond, se = TRUE)
        if (is.null(wm)) notes <- union(notes, "The model with the standard errors could not be estimated, so the Wald tests are not shown.")
        else run(wm, "add", TRUE, "W")
      }
      for (tst in c("LRT", "W")) {
        at <- which(vapply(rows, function(r) identical(r$test, tst), TRUE))
        if (length(at) == 0) next
        adj <- stats::p.adjust(vapply(rows[at], function(r) r$p, 0), method = plan$padj)
        for (i in seq_along(at)) rows[[at[i]]]$adjp <- adj[i]
      }
      ord <- order(match(vapply(rows, function(r) r$item, ""), tested), as.integer(substring(vapply(rows, function(r) r$step, ""), 2)),
                   match(vapply(rows, function(r) r$test, ""), c("LRT", "W")))
      for (r in rows[ord]) {
        vals <- private$.tidyValues(r[c("stat", "df", "p", "adjp", "AIC", "SABIC", "HQ", "BIC")])
        vals$item <- r$item; vals$step <- lab(r$step); vals$test <- r$test
        table$addRow(rowKey = paste(r$item, r$step, r$test, sep = "|"), values = vals)
      }
      if (identical(step, "d") && !("a1" %in% cond))
        notes <- union(notes, paste0("The slope a is not ticked in \"Parameters to test\", so it is free across the groups. The graded model is estimated with intercepts d (the location of a step is -d/a): ",
                                     "with different slopes equal intercepts do not mean equal step locations. Tick a for tests of the step locations."))
      notes <- c(notes, plan$notes)
      for (i in seq_len(max(6L, length(notes))))
        table$setNote(paste0("n", i), if (i <= length(notes)) notes[i] else NULL)
    },

    .rmsdOn = function() isTRUE(self$options$es_rmsd) && private$.polytomousType() && private$.groupsReady(),

    .declareRmsd = function() {
      if (!private$.rmsdOn())
        return()
      table <- private$.res()$DIFRmsd
      for (g in private$.groupLevels())
        table$addColumn(name = paste0("g_", make.names(g)), title = g, superTitle = "Group", type = "number", format = "zto")
    },

    .fillRmsd = function() {
      if (!private$.rmsdOn())
        return()
      table <- private$.res()$DIFRmsd
      if (table$rowCount > 0)
        return()
      if (private$.nested()) {
        table$setNote("nested", "RMSD is not available for the nested logit models.")
        return()
      }
      items <- private$.asChr(self$options$items)
      pooled <- private$.fitModel(private$.mirtType(), model = private$.mirtModel(), inv = items, null = FALSE)
      if (is.null(pooled)) {
        table$setNote("fit", paste0("The model with all items equal across the groups could not be estimated",
                                    if (!is.null(private$.lastFitError)) paste0(" (mirt: ", sub("[[:space:]]+$", "", private$.lastFitError), ")") else "", "."))
        return()
      }
      r <- tryCatch(suppressWarnings(suppressMessages(mirt::RMSD_DIF(pooled))), error = function(e) e)
      if (inherits(r, "error")) {
        table$setNote("rmsd", paste0("RMSD could not be computed (mirt: ", sub("[[:space:]]+$", "", conditionMessage(r)), ")."))
        return()
      }
      groups <- private$.groupLevels()
      first <- as.data.frame(r[[1]])
      for (i in seq_len(nrow(first))) {
        item <- rownames(first)[i]
        for (k in seq_len(ncol(first))) {
          vals <- list(item = item, cat = as.character(k - 1L))
          for (g in groups) {
            m <- r[[g]]
            vals[[paste0("g_", make.names(g))]] <- if (is.null(m)) NA_real_ else as.data.frame(m)[i, k]
          }
          table$addRow(rowKey = paste0(item, "|", k), values = private$.tidyValues(vals))
        }
      }
      table$setNote("model", NULL)
    },

    .effectWanted = function() (private$.effectOn() || private$.catsOn()) && private$.two() && private$.groupsReady(),

    .declareEffect = function() {
      res <- private$.res()
      if (!private$.effectWanted())
        return()
      items <- private$.asChr(self$options$items)
      cols <- c(private$.effectColumns(), private$.difColumns())
      effect <- res$DIFEffect
      for (col in cols)
        effect$addColumn(name = gsub("[^A-Za-z0-9]", "_", col$name), title = col$title, superTitle = if (nzchar(col$super)) col$super else NULL,
                         type = "number", format = "zto")
      for (item in items)
        effect$addRow(rowKey = item, values = list(item = item))
      if (private$.catsOn()) {
        cats <- res$DIFCatEffect
        for (col in private$.catColumns())
          cats$addColumn(name = col$name, title = col$title, type = "number", format = "zto")
      }
    },

    .fillEffects = function(fit) {
      res <- private$.res()
      effect <- res$DIFEffect
      cats <- res$DIFCatEffect
      wanted <- private$.effectOn()
      if (wanted && !private$.two()) {
        effect$setNote("groups", "The effect sizes of DIF are available for two groups.")
        return()
      }
      if ((wanted || private$.catsOn()) && private$.nested()) {
        if (wanted)
          effect$setNote("nested", private$.nestedEffectsText("The effect sizes of DIF"))
        if (private$.catsOn())
          cats$setNote("nested", private$.nestedEffectsText("The effect sizes of DIF"))
        return()
      }
      if (!private$.effectWanted())
        return()
      model <- fit$model
      items <- private$.asChr(self$options$items)
      wanted <- wanted && !effect$isFilled()
      if (wanted && length(private$.effectColumns()) > 0) {
        es <- tryCatch(suppressWarnings(suppressMessages(mirt::empirical_ES(model))), error = function(e) e)
        if (inherits(es, "error")) {
          effect$setNote("es", paste0("The effect sizes of the items could not be computed (mirt: ", sub("[[:space:]]+$", "", conditionMessage(es)), ")."))
        } else {
          for (i in seq_along(items))
            effect$setRow(rowKey = items[i], values = private$.tidyValues(stats::setNames(
              lapply(private$.effectColumns(), function(col) if (col$name %in% colnames(es)) es[i, col$name] else NA_real_),
              vapply(private$.effectColumns(), function(col) gsub("[^A-Za-z0-9]", "_", col$name), ""))))
        }
      }
      if (wanted && length(private$.difColumns()) > 0) {
        d <- tryCatch(suppressWarnings(suppressMessages(mirt::DRF(model, DIF = TRUE))), error = function(e) e)
        if (inherits(d, "error")) {
          effect$setNote("drf", paste0("The differential item functioning could not be computed (mirt: ", sub("[[:space:]]+$", "", conditionMessage(d)), ")."))
        } else {
          for (i in seq_along(items)) {
            row <- d[d$item == items[i], , drop = FALSE]
            if (nrow(row) == 0)
              next
            effect$setRow(rowKey = items[i], values = private$.tidyValues(stats::setNames(
              lapply(private$.difColumns(), function(col) row[[col$name]][1]),
              vapply(private$.difColumns(), function(col) gsub("[^A-Za-z0-9]", "_", col$name), ""))))
          }
        }
      }
      what <- if (length(private$.mainInv()) == 0) "no anchor items: the item parameters are free in each group"
              else sprintf("the anchor items equal across the groups, the other items free: %s", private$.invList(private$.mainInv()))
      note <- sprintf("Computed for the model of the first table of item parameters (%s).", what)
      if (length(private$.mainInv()) == 0)
        note <- paste(note, "The groups are not linked: each group has its own latent scale (mean 0, variance 1), so the differences between the groups",
                      "include their differences in the latent trait. Select anchor items to link the groups.")
      effect$setNote("model", NULL)
      if (private$.catsOn() && cats$rowCount == 0) {
        d <- tryCatch(suppressWarnings(suppressMessages(mirt::DRF(model, DIF = TRUE, DIF.cats = TRUE))), error = function(e) e)
        if (inherits(d, "error") || !all(c("item", "cat") %in% names(d))) {
          cats$setNote("drf", "The differential category functioning could not be computed.")
        } else {
          for (i in seq_len(nrow(d))) {
            key <- paste0(d$item[i], "|", d$cat[i])
            vals <- private$.tidyValues(stats::setNames(lapply(private$.catColumns(), function(col) d[[col$name]][i]),
                                                       vapply(private$.catColumns(), function(col) col$name, "")))
            cats$addRow(rowKey = key, values = c(list(item = as.character(d$item[i]), cat = as.character(d$cat[i])), vals))
          }
        }
      }
    },

    .difPlotItems = function() {
      items <- private$.asChr(self$options$items)
      chosen <- private$.difSelected("dif_plot_items")
      match(chosen, items)
    },

    .dif_plot = function(image, ggtheme, theme, ...) {
      model <- private$.plotModel()
      idx <- private$.difPlotItems()
      if (is.null(model) || !private$.twoModel() || length(idx) == 0)
        return(FALSE)
      if (private$.nested())
        return(private$.drawMessage("Not available", private$.nestedEffectsText("The DIF plot", "is")))
      range <- private$.plotRange()
      plot <- tryCatch(suppressWarnings(suppressMessages(mirt::DRF(model, plot = TRUE, focal_items = idx, DIF = TRUE,
                                                                   theta_lim = if (is.null(range)) c(-6, 6) else range))),
                       error = function(e) NULL)
      if (is.null(plot) || !length(plot$panel.args))
        return(private$.drawMessage("Not available", "The DIF plot could not be computed."))
      items <- private$.asChr(self$options$items)
      labels <- if (length(plot$condlevels)) as.character(plot$condlevels[[1]]) else items[idx]
      show_name <- length(plot$panel.args) > 1L || isTRUE(self$options$item_label)
      plots <- lapply(seq_along(plot$panel.args), function(k) {
        a <- plot$panel.args[[k]]
        name <- if (k <= length(labels)) labels[k] else items[idx[k]]
        if (!(name %in% items) && k <= length(idx)) name <- items[idx[k]]
        private$.gg_srf(a$x, a$y, NULL, NULL, "jamirtSDIF", if (show_name) name else NULL)
      })
      if (length(plots) == 1L) return(private$.ggDraw(plots[[1]]))
      private$.ggDraw(patchwork::wrap_plots(plots, ncol = 1))
    },

    .gg_srf = function(x, y, lower, upper, ylab, name) {
      p <- ggplot2::ggplot()
      if (!is.null(lower) && !is.null(upper))
        p <- p + ggplot2::geom_ribbon(data = data.frame(x = x, lo = lower, hi = upper), ggplot2::aes(x = x, ymin = lo, ymax = hi), fill = "grey85")
      p <- p + ggplot2::geom_hline(yintercept = 0, colour = "black", linetype = "dashed", linewidth = 0.6) +
        ggplot2::geom_line(data = data.frame(x = x, y = y), ggplot2::aes(x = x, y = y), colour = "black", linewidth = 0.9) +
        ggplot2::labs(x = quote(theta), y = ylab) + private$.ggTheme()
      if (!is.null(name)) p <- p + private$.ggItemName(name)
      p
    },

    .dtfAnchors = function() private$.difSelected("dtf_anchors"),

    .nestedEffectsText = function(what, verb = "are") {
      paste0(what, " ", verb, " not available for nested logistic models: mirt cannot make the models of the groups from them.")
    },

    .dtfOn = function() length(private$.dtfAnchors()) > 0 && private$.two() && private$.groupsReady(),

    .dtfWanted = function() isTRUE(self$options$dtf_test) || isTRUE(self$options$dtf_plot),

    .dtfDraws = function() {
      n <- suppressWarnings(as.integer(self$options$dtf_draws))
      if (length(n) != 1 || is.na(n)) 100L else max(n, 40L)
    },

    .dtfSeconds = 180,

    .limited = function(expr, seconds = private$.dtfSeconds) {
      setTimeLimit(elapsed = seconds, transient = TRUE)
      on.exit(setTimeLimit(elapsed = Inf, transient = TRUE), add = TRUE)
      expr
    },

    .timedOut = function(e) inherits(e, "error") && grepl("time limit", conditionMessage(e), fixed = TRUE),

    .timeoutText = function(what)
      sprintf("%s could not be computed within %d minutes. Use fewer draws or fewer items.", what, as.integer(private$.dtfSeconds %/% 60)),

    .dtfModel = function() {
      holder <- private$.res()$dtfState
      state <- private$.stateOf(holder)
      need_se <- private$.dtfWanted()
      if (!is.null(state) && (!need_se || isTRUE(state$se)))
        return(state)
      anchors <- private$.dtfAnchors()
      main <- private$.stateOf(private$.res()$modelState)
      fit <- NULL
      if (!is.null(main$model) && setequal(main$inv, anchors)) {
        if (!need_se) {
          fit <- main$model
        } else if (!private$.dentype() %in% c("EH", "EHW")) {
          fit <- private$.fitModel(private$.mirtType(), model = private$.mirtModel(), inv = anchors, se = TRUE,
                                   pars = mirt::mod2values(main$model), extra = list(TOL = NaN))
          if (!is.null(fit) && !isTRUE(tryCatch(mirt::extract.mirt(fit, "secondordertest"), error = function(e) TRUE)))
            fit <- NULL
        }
      }
      if (is.null(fit))
        fit <- private$.fitModel(private$.mirtType(), model = private$.mirtModel(), inv = anchors, se = need_se)
      value <- if (is.null(fit)) list(status = "error", se = need_se)
               else list(status = "ok", model = fit, se = need_se)
      holder$setState(private$.packModels(value))
      value
    },

    .declareDTF = function() {
      res <- private$.res()
      if (!private$.dtfOn())
        return()
      res$DTFEffect$addRow(rowKey = "s", values = list(row = "Signed DTF"))
      res$DTFEffect$addRow(rowKey = "u", values = list(row = "Unsigned DTF"))
      if (isTRUE(self$options$dtf_test)) {
        res$DTFTest$addRow(rowKey = "s", values = list(row = "sDTF"))
        res$DTFTest$addRow(rowKey = "u", values = list(row = "uDTF"))
      }
    },

    .fillDTF = function() {
      res <- private$.res()
      anchors <- private$.dtfAnchors()
      if (!private$.itemsReady())
        return()
      if (length(anchors) == 0)
        return()
      if (!private$.two()) {
        res$DTFEffect$setNote("groups", "The functions of differential test functioning are available for two groups.")
        return()
      }
      if (!private$.dtfOn())
        return()
      if (private$.nested()) {
        res$DTFEffect$setNote("nested", private$.nestedEffectsText("The functions of differential test functioning"))
        return()
      }
      if (res$DTFEffect$isFilled() && (!isTRUE(self$options$dtf_test) || res$DTFTest$isFilled()))
        return()
      state <- private$.dtfModel()
      if (!identical(state$status, "ok")) {
        res$DTFEffect$setNote("fit", "The model with the anchor items could not be estimated.")
        return()
      }
      model <- state$model
      if (!res$DTFEffect$isFilled()) {
        d <- tryCatch(suppressWarnings(suppressMessages(private$.limited(mirt::DTF(model)))), error = function(e) e)
        if (inherits(d, "error")) {
          res$DTFEffect$setNote("dtf", if (private$.timedOut(d)) private$.timeoutText("The effect sizes")
                                       else paste0("The effect sizes could not be computed (mirt: ", sub("[[:space:]]+$", "", conditionMessage(d)), ")."))
        } else {
          get <- function(name) { v <- d[name]; if (length(v) == 1 && !is.na(v)) unname(v) else NA_real_ }
          res$DTFEffect$setRow(rowKey = "s", values = private$.tidyValues(list(row = "Signed DTF", unstd = get("sDTF.score"), std = get("sDTF(%).score"))))
          res$DTFEffect$setRow(rowKey = "u", values = private$.tidyValues(list(row = "Unsigned DTF", unstd = get("uDTF.score"), std = get("uDTF(%).score"))))
        }
      }
      if (isTRUE(self$options$dtf_test) && !res$DTFTest$isFilled()) {
        d <- private$.withFixedSeed(tryCatch(suppressWarnings(suppressMessages(
          private$.limited(mirt::DRF(model, draws = private$.dtfDraws())))), error = function(e) e))
        if (inherits(d, "error") || !all(c("X2", "df", "p") %in% names(d))) {
          res$DTFTest$setNote("draws", if (private$.timedOut(d)) private$.timeoutText("The test of DTF")
            else paste0("The test of DTF could not be computed",
                        if (inherits(d, "error")) paste0(" (mirt: ", sub("[[:space:]]+$", "", conditionMessage(d)), ")") else "", "."))
        } else {
          for (k in c("s", "u")) {
            row <- d[paste0(k, "DRF"), ]
            res$DTFTest$setRow(rowKey = k, values = private$.tidyValues(list(
              row = paste0(k, "DTF"), stat = suppressWarnings(as.numeric(row$X2)), df = suppressWarnings(as.numeric(row$df)),
              p = suppressWarnings(as.numeric(row$p)))))
          }
          res$DTFTest$setNote("draws", NULL)
        }
      }
    },

    .prepareDtfPlot = function() {
      image <- private$.res()$dtf_plot_img
      if (!isTRUE(self$options$dtf_plot) || !is.null(private$.stateOf(image)))
        return()
      if (length(private$.dtfAnchors()) == 0 || !private$.twoModel())
        return()
      if (private$.nested()) {
        image$setState(list(message = private$.nestedEffectsText("The DTF plot", "is")))
        return()
      }
      state <- private$.dtfModel()
      if (!identical(state$status, "ok"))
        return()
      range <- private$.plotRange()
      plot <- private$.withFixedSeed(tryCatch(suppressWarnings(suppressMessages(
        private$.limited(mirt::DTF(state$model, plot = "sDTF", draws = private$.dtfDraws(), npts = 300,
                                   theta_lim = if (is.null(range)) c(-6, 6) else range)))), error = function(e) e))
      if (inherits(plot, "error") || !length(plot$panel.args)) {
        image$setState(list(message = if (inherits(plot, "error") && private$.timedOut(plot)) private$.timeoutText("The DTF plot")
                                      else "The DTF plot could not be computed."))
        return()
      }
      a <- plot$panel.args[[1]]
      common <- plot$panel.args.common
      image$setState(list(x = as.numeric(a$x), y = as.numeric(a$y), lower = as.numeric(common$lower), upper = as.numeric(common$upper)))
    },

    .dtf_plot = function(image, ggtheme, theme, ...) {
      state <- private$.stateOf(image)
      if (is.null(state))
        return(FALSE)
      if (!is.null(state$message))
        return(private$.drawMessage("Not available", state$message))
      private$.ggDraw(private$.gg_srf(state$x, state$y, state$lower, state$upper, "jamirtSDTF", NULL))
    },

    .fillAreaInfo = function(fitted_model) {
      table  <- private$.res()$AreaInfo
      bounds <- private$.areaBounds()
      if (!isTRUE(self$options$areainfo) || is.null(bounds) || private$.unipolar() || isTRUE(private$.stateOf(table)$failed))
        return()
      groups <- private$.groupLevels()
      if (!private$.needsValue(table, private$.gKey("Selected", groups[1]), "area"))
        return()
      ok <- tryCatch({
        for (i in seq_along(groups)) {
          gm <- private$.groupModel(fitted_model, i)
          area_info <- mirt::areainfo(gm, theta_lim = bounds)
          g <- groups[i]
          table$setRow(rowKey = private$.gKey("Selected", g), values = private$.tidyValues(
            list(row = "Selected", group = g, area = area_info$Info)))
          table$setRow(rowKey = private$.gKey("Total", g), values = private$.tidyValues(
            list(row = "Total", group = g, area = area_info$TotalInfo)))
          table$setRow(rowKey = private$.gKey("Proportion", g), values = private$.tidyValues(
            list(row = "%", group = g, area = area_info$Proportion * 100)))
        }
        TRUE
      }, error = function(e) FALSE)
      if (!ok)
        table$setState(list(failed = TRUE))
    },

    .ltWanted = function() isTRUE(self$options$lt_means) || isTRUE(self$options$lt_vars),

    .ltKeys = function() {
      criteria <- intersect(c("aic", "bic", "sabic", "hq"), private$.asChr(self$options$lt_comparison))
      based <- as.character(self$options$lt_delta_based)
      c("chi_sq",
        if (length(criteria) > 0) paste0("delta_", criteria),
        paste0("delta_", c("rmsea", "cfi", "tli", if (!identical(based, "G2")) "srmsr")))
    },

    .ltInv = function() {
      items <- private$.asChr(self$options$items)
      anchors <- intersect(private$.asChr(self$options$dif_anchors), items)
      if (length(anchors) > 0) anchors else items
    },

    .ltModels = function() {
      holder <- private$.res()$ltState
      cached <- private$.stateOf(holder)
      if (!is.null(cached))
        return(cached)
      o <- self$options
      inv <- private$.ltInv()
      held <- c(if (!isTRUE(o$lt_means)) "free_means", if (!isTRUE(o$lt_vars)) "free_var")
      free <- c("free_means", "free_var")
      converged <- function(m) !is.null(m) && isTRUE(tryCatch(mirt::extract.mirt(m, "converged"), error = function(e) TRUE))
      m1 <- private$.fitModel(private$.mirtType(), model = private$.mirtModel(), inv = inv, free = free)
      m0 <- private$.fitModel(private$.mirtType(), model = private$.mirtModel(), inv = inv, free = held)
      value <- list(status = "failed", why = if (is.null(m1) || is.null(m0)) "mirt could not estimate one of the models" else
        "one of the models did not converge")
      if (converged(m1) && converged(m0)) {
        a <- tryCatch(anova(m0, m1), error = function(e) NULL)
        if (!is.null(a) && all(is.finite(c(a$AIC, a$BIC))))
          value <- list(status = "ok", anova = a, m1 = m1, m0 = m0, m2 = list(), inv = inv)
        else
          value$why <- "the likelihoods of the models could not be compared"
      }
      holder$setState(private$.packModels(value))
      value
    },

    .fillLatentTest = function() {
      res <- private$.res(); o <- self$options
      table <- res$LatentTest
      if (!private$.ltWanted())
        return()
      what <- paste(c(if (isTRUE(o$lt_means)) "Means", if (isTRUE(o$lt_vars)) "Variances"), collapse = " and ")
      table$setTitle(paste("Equality of the Latent", what))
      keys <- private$.ltKeys(); labels <- private$.compLabels
      if (!identical(as.character(table$rowKeys), keys)) {
        if (length(table$rowKeys) > 0)
          table$deleteRows()
        for (key in keys)
          table$addRow(rowKey = key, values = list(Index = labels[[key]]))
      }
      cmp <- private$.ltModels()
      if (!identical(cmp$status, "ok")) {
        table$setNote("lt", paste0("The comparison could not be made: ", cmp$why, "."))
        return()
      }
      a <- cmp$anova
      row <- function(key, ...) table$setRow(rowKey = key, values = private$.tidyValues(c(list(Index = labels[[key]]), list(...))))
      row("chi_sq", Value = a$X2[2], df = a$df[2], p = a$p[2])
      for (index in c("aic", "bic", "sabic", "hq")) {
        key <- paste0("delta_", index)
        if (key %in% keys)
          row(key, Value = a[[toupper(index)]][1] - a[[toupper(index)]][2], df = "", p = "")
      }
      based <- as.character(o$lt_delta_based)
      fit_keys <- intersect(keys, c("delta_rmsea", "delta_cfi", "delta_tli", "delta_srmsr"))
      problem <- NULL
      if (length(fit_keys) > 0) {
        if (identical(based, "G2")) {
          cur <- as.list(cmp$m1@Fit); alt <- as.list(cmp$m0@Fit)
        } else {
          m2 <- cmp$m2[[based]]
          if (is.null(m2)) {
            type <- switch(based, M2 = NULL, M2star = "M2*", C2 = "C2")
            run <- function(m) tryCatch(private$.m2(m, type), error = function(e) sub("[[:space:]]+$", "", conditionMessage(e)))
            m2 <- list(current = run(cmp$m1), alt = run(cmp$m0))
            cmp$m2[[based]] <- m2
            private$.res()$ltState$setState(private$.packModels(cmp))
          }
          if (is.character(m2$current) || is.character(m2$alt))
            problem <- sprintf("The differences could not be computed with %s (mirt: %s).", unname(private$.fitLabels[based]),
                               if (is.character(m2$current)) m2$current else m2$alt)
          else {
            cur <- as.list(m2$current); alt <- as.list(m2$alt)
            cur$SRMSR <- private$.srmsr(m2$current); alt$SRMSR <- private$.srmsr(m2$alt)
          }
        }
        for (key in fit_keys) {
          index <- toupper(sub("^delta_", "", key))
          value <- if (is.null(problem)) {
            d <- suppressWarnings(as.numeric(alt[[index]]) - as.numeric(cur[[index]]))
            if (length(d) == 1 && is.finite(d)) d else NA_real_
          } else NA_real_
          row(key, Value = value, df = "", p = "")
        }
      }
      table$setNote("deltafail", problem)
      anchors <- intersect(private$.asChr(o$dif_anchors), private$.asChr(o$items))
      table$setNote("lt", NULL)
    },

    .ldCorrLabel = function() {
      if (identical(as.character(self$options$ld_corr), "q3")) "Q₃" else "Signed Cramér's V"
    },

    .difDisplay = function(ready, model_ok) {
      res <- private$.res()
      o <- self$options
      usable <- ready && model_ok
      plan <- if (ready) private$.difPlan() else NULL
      state <- private$.stateOf(res$modelState)
      searched <- !is.null(state) && !is.null(state$dif)
      names_ <- private$.asChr(o$items)

      title <- private$.paramsTitle()
      has2 <- usable && !is.null(plan) && isTRUE(plan$second)
      has3 <- usable && !is.null(plan) && isTRUE(plan$third)
      res$CoefsC$setTitle(paste0(title, if (isTRUE(plan$third)) " - Constrained before testing" else " - Constrained"))
      res$CoefsC$setVisible(has2 && !(searched && is.null(state$model2)))
      res$CoefsA$setTitle(paste0(title, " - Constrained after testing"))
      res$CoefsA$setVisible(has3 && !(searched && is.null(state$model3)))
      list_items <- function(x) if (length(x) == 0) "none" else paste(x, collapse = ", ")
      if (ready) {
        inv1 <- if (!is.null(state$inv)) state$inv else plan$inv1
        if (isTRUE(plan$second)) {
          inv2 <- if (!is.null(state$inv2)) state$inv2 else plan$inv2
        }
        if (has3 && !is.null(state$inv3)) {
          flagged <- state$dif$flagged
        }
      }

      why <- NULL
      if (ready && !isTRUE(plan$dif) && length(plan$tested) > 0) {
        why <- if (length(plan$pars) == 0) "No parameter to test is selected: select at least one in \"Parameters to test\" to test the items for DIF."
               else "No test is selected: select the likelihood ratio test or the Wald test to test the items for DIF."
      }
      res$Coefs$setNote("dif", why)
      res$DIFTable$setVisible(usable && !is.null(plan) && plan$dif)
      wanted <- usable && private$.effectOn()
      res$DIFEffect$setVisible(wanted)
      res$DIFCatEffect$setVisible(usable && private$.catsOn() && private$.two())
      res$DIFRmsd$setVisible(usable && private$.rmsdOn())
      res$DSFTable$setVisible(usable && private$.dsfOn())
      res$dif_plot_img$setVisible(usable && isTRUE(o$dif_plot) && private$.two() && length(private$.difPlotItems()) > 0)
      anchors <- if (ready) private$.dtfAnchors() else character()
      dtf <- usable && length(anchors) > 0
      res$DTFEffect$setVisible(dtf)
      res$DTFTest$setVisible(dtf && private$.two() && isTRUE(o$dtf_test))
      res$dtf_plot_img$setVisible(dtf && private$.two() && isTRUE(o$dtf_plot))
    },

    .sizeDifImages = function() {
      res <- private$.res()
      n <- if (private$.itemsReady()) max(1L, length(private$.difPlotItems())) else 1L
      nc <- min(n, 3L)
      private$.setImageSize(res$dif_plot_img, max(450, 330 * nc), max(400, 300 * ceiling(n / nc) + 60))
    },

    .srmsr = function(m) {
      cols <- grep("^SRMSR", names(m), value = TRUE)
      if (length(cols) == 0)
        return(NA_real_)
      values <- suppressWarnings(as.numeric(unlist(m[cols])))
      if (all(is.na(values))) NA_real_ else mean(values, na.rm = TRUE)
    },

    .groupNames = function() {
      model <- private$.stateOf(private$.res()$modelState)$model
      if (is.null(model)) character() else as.character(model@Data$groupNames)
    },

    .groupModels = function(model) {
      lv <- as.character(model@Data$groupNames)
      out <- lapply(seq_along(lv), function(i) private$.groupModel(model, i))
      names(out) <- lv
      if (any(vapply(out, is.null, TRUE)))
        stop("the model of a group could not be extracted")
      out
    },

    .plotGroup = NULL,

    .rxx_plot = function(image_rxx, ...) {
      private$.rxx_plotSingle(image_rxx, ...)
    },

    .infoLossData = function(model) {
      gm <- private$.groupModels(model)
      found <- lapply(gm, function(m) private$.infoLossDataSingle(m))
      bad <- Filter(function(x) !is.null(x$error), found)
      if (length(bad) > 0)
        return(bad[[1]])
      list(theta = found[[1]]$theta, loss = vapply(found, function(x) as.numeric(x$loss), numeric(length(found[[1]]$loss))))
    },

    .infoloss_plot = function(image_infoloss, ...) {
      private$.infoloss_plotSingle(image_infoloss, ...)
    },

    .itemLocations = function(model) {
      if (!inherits(model, "MultipleGroupClass"))
        return(private$.itemLocationsSingle(model))
      gm <- private$.groupModels(model)
      found <- lapply(names(gm), function(g) {
        loc <- private$.itemLocationsSingle(gm[[g]])
        if (is.null(loc)) NULL else data.frame(loc, group = g, stringsAsFactors = FALSE)
      })
      if (any(vapply(found, is.null, TRUE)))
        return(NULL)
      out <- do.call(rbind, found)
      out$group <- factor(out$group, levels = names(gm))
      out
    },

    .ab_plot = function(image_ab, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (!private$.needPackages(c("ggplot2", "ggrepel"))) return(TRUE)
      private$.gg_abGroups(plotData)
    },

    .wright_plot = function(image_wright, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (!private$.needPackages(c("ggplot2", "patchwork"))) return(TRUE)
      private$.gg_wrightGroups(plotData)
    },

    .envelopeModel = function() NULL,

    .tic_plot = function(image_tic, ...) {
      private$.tic_plotSingle(image_tic, ...)
    },

    .guttman_plot = function(image_guttman, ...) {
      private$.plotGroup <- 1L
      on.exit(private$.plotGroup <- NULL, add = TRUE)
      private$.guttman_plotOne(image_guttman, ...)
    },

    .modal_plot = function(image_modal, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (!private$.needPackages("ggplot2")) return(TRUE)
      private$.gg_modalGroups(plotData)
    },

    .gg_thetaGroups = function(model) {
      if (!is.null(private$.knownThetaVar())) {
        private$.drawMessage("Not available", "The latent trait is not estimated when fixed ability estimates are used.")
        return(TRUE)
      }
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      method <- private$.factorScoreMethod()
      groups <- private$.groupNames()
      if (identical(method, "EAP")) {
        posterior <- tryCatch(mirt::extract.mirt(model, "thetaPosterior"), error = function(e) NULL)
        if (is.null(posterior) || length(posterior) != length(groups)) {
          private$.drawMessage("Not available", "There is no posterior distribution of the latent trait for these estimates.")
          return(TRUE)
        }
        d <- do.call(rbind, lapply(seq_along(groups), function(g) {
          x <- as.numeric(posterior[[g]]$Theta); w <- as.numeric(posterior[[g]]$posterior)
          step <- if (length(x) > 1) stats::median(diff(x)) else 1
          data.frame(theta = x, density = w / sum(w) / step, group = groups[g])
        }))
        d$group <- factor(d$group, levels = groups)
        layer <- ggplot2::geom_density(data = d, ggplot2::aes(x = theta, y = density, fill = group, colour = group), stat = "identity", alpha = 0.25)
      } else {
        theta <- if (!(private$.unipolar() && identical(method, "WML")))
          tryCatch(as.numeric(do.call(mirt::fscores, list(model, method = if (identical(method, "WML")) "WLE" else method))), error = function(e) NULL)
        group <- private$.personGroups(model)
        usable <- !is.null(theta) && length(theta) == length(group)
        if (usable) usable <- is.finite(theta) & private$.personAnswered(model)
        d <- if (!isFALSE(usable) && !is.null(theta)) data.frame(theta = theta[usable], group = factor(as.character(group[usable]), levels = groups))
        if (is.null(d) || any(table(d$group) < 2)) {
          private$.drawMessage("Not available",
            sprintf("There are not enough finite estimates of the latent trait by the %s method in every group.", method))
          return(TRUE)
        }
        layer <- ggplot2::geom_density(data = d, ggplot2::aes(x = theta, fill = group, colour = group), alpha = 0.25)
      }
      colours <- private$.ggGroupColours(length(groups), "map")
      p <- ggplot2::ggplot() + layer + ggplot2::coord_cartesian(xlim = range) +
        ggplot2::scale_fill_manual(name = "Group", values = colours) + ggplot2::scale_colour_manual(name = "Group", values = colours)
      private$.ggPrint(p + ggplot2::labs(x = quote(theta), y = "Probability density") + private$.ggTheme(legend = TRUE))
    },

    .gg_testfitcurveGroups = function(model) {
      if (!is.null(private$.knownThetaVar())) {
        private$.drawMessage("Not available", "The latent trait is not estimated when fixed ability estimates are used.")
        return(TRUE)
      }
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      n_items <- ncol(model@Data$data)
      theta <- private$.thetaGrid(range, 200)
      gm <- private$.groupModels(model)
      groups <- names(gm)
      expected <- lapply(gm, function(m) tryCatch(
        if (private$.nested()) rowSums(private$.correctProb(m, seq_len(n_items), theta))
        else as.numeric(mirt::expected.test(m, matrix(theta, ncol = 1))),
        error = function(e) NULL))
      observed <- lapply(groups, function(g) {
        private$.gview <- g
        on.exit(private$.gview <- NULL)
        tryCatch(private$.observedTotals(gm[[g]]), error = function(e) NULL)
      })
      names(observed) <- groups
      if (any(vapply(expected, is.null, TRUE)) || any(vapply(observed, is.null, TRUE))) {
        private$.drawMessage("Not available",
          if (any(vapply(expected, is.null, TRUE))) "The expected total score could not be computed for the selected model and data."
          else sprintf(paste0("The observed total scores could not be computed: there are too few persons with an estimate of the latent ",
                              "trait for %d bins in every group (each bin needs at least two persons)."), private$.bins()))
        return(TRUE)
      }
      lines <- do.call(rbind, lapply(groups, function(g) data.frame(theta = theta, y = expected[[g]], group = g)))
      points <- do.call(rbind, lapply(groups, function(g) data.frame(theta = observed[[g]]$theta, y = observed[[g]]$score, group = g)))
      lines$group <- factor(lines$group, levels = groups); points$group <- factor(points$group, levels = groups)
      labs2 <- c("Test characteristic curve", "Observed data")
      colours <- private$.ggGroupColours(length(groups), "curve")
      p <- ggplot2::ggplot() +
        ggplot2::geom_line(data = lines, ggplot2::aes(x = theta, y = y, colour = group, linetype = labs2[1])) +
        ggplot2::geom_point(data = points, ggplot2::aes(x = theta, y = y, colour = group, shape = labs2[2])) +
        ggplot2::scale_colour_manual(name = "Group", values = colours) +
        ggplot2::scale_linetype_manual(name = "Test score", values = stats::setNames("solid", labs2[1])) +
        ggplot2::scale_shape_manual(name = NULL, values = stats::setNames(19, labs2[2])) +
        ggplot2::guides(colour = ggplot2::guide_legend(order = 1, override.aes = list(shape = NA)),
                        linetype = ggplot2::guide_legend(order = 2, override.aes = list(colour = "black")),
                        shape = ggplot2::guide_legend(order = 3, override.aes = list(colour = "black"))) +
        ggplot2::coord_cartesian(ylim = c(observed[[1]]$floor[1], observed[[1]]$top[1]))
      private$.ggPrint(p + ggplot2::labs(x = quote(theta), y = private$.ggLabels$score) + private$.ggTheme(legend = TRUE) +
                         ggplot2::theme(legend.box = "vertical"))
    },

    .gg_abGroups = function(model) {
      loc <- private$.itemLocations(model)
      loc <- if (!is.null(loc)) loc[is.finite(loc$a) & is.finite(loc$b), , drop = FALSE]
      if (is.null(loc) || nrow(loc) == 0) {
        private$.drawMessage("Not available", "The discriminations and the difficulties of the items could not be computed.")
        return(TRUE)
      }
      colours <- private$.ggGroupColours(nlevels(loc$group), "curve")
      plot <- ggplot2::ggplot(loc, ggplot2::aes(x = b, y = a, label = item, colour = group)) +
        private$.shadeLayers("x") +
        ggplot2::geom_point() +
        ggrepel::geom_text_repel(seed = 1, max.overlaps = Inf, size = 16 / ggplot2::.pt, show.legend = FALSE) +
        ggplot2::scale_colour_manual(name = "Group", values = colours) +
        private$.ggTheme(legend = TRUE) +
        ggplot2::labs(x = quote(italic(b)), y = quote(italic(a)))
      print(plot)
      TRUE
    },

    .gg_wrightGroups = function(model) {
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      if (!is.null(private$.knownThetaVar())) {
        private$.drawMessage("Not available", "The latent trait is not estimated when fixed ability estimates are used.")
        return(TRUE)
      }
      loc <- private$.itemLocations(model)
      theta <- tryCatch(as.numeric(do.call(mirt::fscores, c(list(model), private$.densityArgs()))), error = function(e) NULL)
      group <- private$.personGroups(model)
      ok <- !is.null(theta) && length(theta) == length(group)
      if (ok) {
        keep <- is.finite(theta) & private$.personAnswered(model)
        persons <- data.frame(theta = theta[keep], group = group[keep])
        ok <- all(vapply(levels(group), function(g) {
          x <- persons$theta[persons$group == g]
          length(x) >= 2 && stats::var(x) > 0
        }, TRUE))
      }
      if (is.null(loc) || !ok) {
        private$.drawMessage("Not available", "The item-person map could not be drawn for the selected model and data.")
        return(TRUE)
      }
      loc$item <- factor(loc$item, levels = unique(loc$item))
      colours <- private$.ggGroupColours(nlevels(group), "map")
      persons_plot <- ggplot2::ggplot(persons, ggplot2::aes(x = theta, fill = group, colour = group)) +
        do.call(ggplot2::geom_density, c(list(alpha = 0.25), private$.lineWidth(0.825))) +
        ggplot2::scale_fill_manual(name = "Group", values = colours) +
        ggplot2::scale_colour_manual(name = "Group", values = colours) +
        ggplot2::scale_x_continuous(limits = range, expand = c(0, 0)) +
        ggplot2::scale_y_reverse() +
        ggplot2::coord_flip() +
        private$.ggTheme(legend = TRUE) +
        ggplot2::theme(axis.line.y = ggplot2::element_blank(), axis.text.y = ggplot2::element_blank(),
                       axis.ticks.y = ggplot2::element_blank(), axis.title.y = ggplot2::element_blank(),
                       axis.line.x = ggplot2::element_line(arrow = grid::arrow(length = grid::unit(0.4, "cm"), type = "open", ends = "first"))) +
        ggplot2::labs(y = "Probability density")
      items_plot <- ggplot2::ggplot(loc, ggplot2::aes(x = item, y = b, colour = group, fill = group)) +
        ggplot2::geom_point(position = ggplot2::position_dodge(width = 0.6), shape = 21, size = 2.2, stroke = 0.8, show.legend = FALSE) +
        ggplot2::scale_colour_manual(name = "Group", values = colours) +
        ggplot2::scale_fill_manual(name = "Group", values = colours) +
        ggplot2::scale_y_continuous(limits = range, expand = c(0, 0), position = "right") +
        private$.ggTheme(legend = TRUE) +
        ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5, size = 16, colour = "black"),
                       axis.line.x = ggplot2::element_line()) +
        ggplot2::labs(x = "Item", y = quote(theta / italic(b)))
      map <- (persons_plot + items_plot + patchwork::plot_layout(widths = c(3, 5), guides = "collect")) &
        ggplot2::theme(plot.margin = ggplot2::margin(5.5, 0, 0, 5.5), legend.position = "bottom")
      suppressWarnings(print(map))
      TRUE
    },

    .ggPatterns = function(n) rep_len(c("stripe", "circle", "crosshatch", "wave", "none"), max(1L, n)),

    .gg_modalGroups = function(model) {
      if (!private$.needPackages("ggpattern")) return(TRUE)
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      index <- private$.plotIndices()
      item_names <- colnames(model@Data$data)
      K <- as.numeric(mirt::extract.mirt(model, "K"))
      lowest <- as.numeric(model@Data$mins)
      index <- index[index <= length(item_names)]
      theta <- seq(range[1], range[2], length.out = 1001)
      gm <- private$.groupModels(model)
      groups <- names(gm); G <- length(groups)
      problem <- NULL
      shelves <- lapply(index, function(i) tryCatch({
        found <- do.call(rbind, lapply(seq_along(gm), function(k) {
          s <- private$.modalShelves(gm[[k]], i, theta)
          if (nrow(s) == 0) NULL else data.frame(s, group = groups[k], offset = k, stringsAsFactors = FALSE)
        }))
        if (is.null(found) || nrow(found) == 0) NULL
        else data.frame(found, item = item_names[i], value = lowest[i] + found$index - 1, stringsAsFactors = FALSE)
      }, error = function(e) { problem <<- conditionMessage(e); NULL }))
      drawn <- !vapply(shelves, is.null, TRUE)
      if (!any(drawn)) {
        private$.drawMessage("Not available",
                             paste0("The modal categories plot could not be drawn for the selected model and items.",
                                    if (!is.null(problem)) paste0(" mirt said: ", trimws(gsub("[[:space:]]+", " ", problem))) else ""))
        return(TRUE)
      }
      index <- index[drawn]
      shelves <- do.call(rbind, shelves[drawn])
      labels <- item_names[index]
      values <- seq(min(lowest), max(lowest + K - 1))
      colours <- stats::setNames(private$.ggPalette(length(values)), values)
      shelves$category <- factor(shelves$value, levels = values)
      shelves$group <- factor(shelves$group, levels = groups)
      step <- 0.8 / G
      shelves$ymin <- shelves$value - 0.4 + step * (shelves$offset - 1)
      shelves$ymax <- shelves$ymin + step
      marks <- do.call(rbind, lapply(index, function(i) do.call(rbind, lapply(seq_along(gm), function(k) {
        m <- tryCatch(private$.modalLocations(gm[[k]], i), error = function(e) NULL)
        if (is.null(m) || nrow(m) == 0) return(NULL)
        m <- m[m$x >= range[1] & m$x <= range[2], , drop = FALSE]
        if (nrow(m) == 0) return(NULL)
        data.frame(item = item_names[i], x = m$x, low = lowest[i] + m$left - 1, high = lowest[i] + m$index - 1, group = groups[k])
      }))))
      patterns <- stats::setNames(private$.ggPatterns(G), groups)
      keys <- data.frame(xmin = NA_real_, xmax = NA_real_, ymin = NA_real_, ymax = NA_real_,
                         category = factor(rep(values, length.out = max(length(values), G)), levels = values),
                         group = factor(rep(groups, length.out = max(length(values), G)), levels = groups))
      diamonds <- function(item, i) {
        mk <- if (is.null(marks)) NULL else marks[marks$item == item, , drop = FALSE]
        if (is.null(mk) || nrow(mk) == 0) return(NULL)
        poly <- private$.modalDiamonds(mk, y0 = lowest[i] - 0.5, hw = 0.016 * diff(range), hh = 0.045 * K[i])
        poly$category <- factor(poly$value, levels = values)
        poly$group <- factor(poly$group, levels = groups)
        list(ggpattern::geom_polygon_pattern(data = poly[poly$part == "fill", ], mapping = ggplot2::aes(x = x, y = y, group = id, fill = category, pattern = group),
                                             colour = NA, pattern_colour = "black", pattern_fill = "black", pattern_density = 0.3,
                                             pattern_spacing = 0.012, pattern_angle = 45, pattern_linewidth = 0.2, inherit.aes = FALSE, show.legend = FALSE),
             ggplot2::geom_polygon(data = poly[poly$part == "outline", ], mapping = ggplot2::aes(x = x, y = y, group = id),
                                   fill = NA, colour = "black", linewidth = 0.5, inherit.aes = FALSE, show.legend = FALSE))
      }
      one <- function(item, i) {
        sh <- shelves[shelves$item == item, , drop = FALSE]
        ggplot2::ggplot(sh) +
          ggpattern::geom_rect_pattern(ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = category, pattern = group),
                                       colour = NA, pattern_colour = "black", pattern_fill = "black", pattern_density = 0.3,
                                       pattern_spacing = 0.05, pattern_angle = 45, pattern_linewidth = 0.3, pattern_key_scale_factor = 0.5) +
          ggpattern::geom_rect_pattern(data = keys, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = category, pattern = group),
                                       na.rm = TRUE, colour = NA, pattern_colour = "black", pattern_fill = "black", pattern_density = 0.3,
                                       pattern_spacing = 0.05, pattern_angle = 45, pattern_linewidth = 0.3, pattern_key_scale_factor = 0.5) +
          ggplot2::geom_blank(data = data.frame(value = c(lowest[i], lowest[i] + K[i] - 1)), ggplot2::aes(y = value), inherit.aes = FALSE) +
          diamonds(item, i) +
          ggplot2::coord_cartesian(xlim = range, ylim = c(lowest[i] - 0.5, lowest[i] + K[i] - 0.5), expand = FALSE, clip = "off") +
          private$.shadeLayers("x") +
          ggplot2::scale_fill_manual(name = "Answer category", values = colours, limits = names(colours), drop = FALSE) +
          ggpattern::scale_pattern_manual(name = "Group", values = patterns, limits = groups, drop = FALSE) +
          ggplot2::scale_y_continuous(breaks = function(limits) seq(ceiling(limits[1] - 1e-8), floor(limits[2] + 1e-8)), expand = c(0, 0.5)) +
          ggplot2::scale_x_continuous(expand = c(0, 0)) +
          ggplot2::guides(fill = ggplot2::guide_legend(order = 1, nrow = ceiling(length(values) / 6), override.aes = list(pattern = "none")),
                          pattern = ggplot2::guide_legend(order = 2, override.aes = list(fill = "white", colour = "black"))) +
          private$.ggItemName(item) +
          ggplot2::labs(x = quote(theta), y = "Modal category") +
          private$.ggTheme(legend = TRUE) +
          ggplot2::theme(panel.grid.major.x = ggplot2::element_line(colour = "grey70", linetype = "dashed", linewidth = 0.3),
                         legend.box = "vertical", legend.key.size = grid::unit(0.9, "cm"),
                         axis.text.x = ggplot2::element_text(margin = ggplot2::margin(t = if (!is.null(marks)) 14 else 2.2)))
      }
      plots <- mapply(one, labels, index, SIMPLIFY = FALSE)
      if (length(plots) == 1L)
        return(private$.ggDraw(plots[[1]]))
      last <- length(plots)
      plots[-last] <- lapply(plots[-last], function(p) p + ggplot2::theme(legend.position = "none"))
      heights <- c(rep(1, last - 1L), 1.35)
      private$.ggDraw(patchwork::wrap_plots(plots, ncol = 1, heights = heights))
    },

    .gg_fitGroups = function(model, what) {
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      gm <- private$.groupModels(model)
      groups <- names(gm)
      colours <- private$.ggGroupColours(length(groups), "curve")
      plots <- list(); problem <- NULL
      for (i in private$.ggFitIndex())
        for (g in seq_along(groups)) {
          got <- tryCatch(
            if (identical(what, "item")) private$.gg_itemfit(gm[[g]], index = i, collect = TRUE, group = groups[g], colour = colours[g],
                                                             palette = stats::setNames(colours, groups))
            else private$.gg_catfit(gm[[g]], index = i, collect = TRUE, group = groups[g],
                                    shapes = stats::setNames(private$.ggShapes(length(groups)), groups)),
            error = function(e) conditionMessage(e))
          if (is.list(got)) plots <- c(plots, got) else problem <- got
        }
      if (!length(plots)) {
        private$.drawMessage("Not available",
          if (!is.null(problem) && nzchar(problem[1])) problem[1]
          else if (identical(what, "item")) "The item fit plot could not be drawn for the selected model and items."
          else "The category fit plot could not be drawn for the selected model and items.")
        return(TRUE)
      }
      private$.ggStack(plots, box = "vertical")
    },

    .computeEmpiricalBounds = function(model, method = private$.empMethod()) {
      if (!inherits(model, "MultipleGroupClass"))
        return(private$.computeEmpiricalBoundsSingle(model, method))
      gm <- private$.groupModels(model)
      found <- lapply(names(gm), function(g) {
        private$.gview <- g
        on.exit(private$.gview <- NULL)
        private$.computeEmpiricalBoundsSingle(gm[[g]], method)
      })
      found <- Filter(function(x) length(x) == 2, found)
      if (length(found) == 0)
        return(NULL)
      lows <- vapply(found, function(x) x[1], 0)
      highs <- vapply(found, function(x) x[2], 0)
      c(if (any(is.na(lows))) NA_real_ else min(lows), if (any(is.na(highs))) NA_real_ else max(highs))
    },

    .personGroups = function(model) {
      missing <- model@Data$completely_missing
      groups <- as.character(model@Data$group)
      n <- length(groups) + length(missing)
      full <- rep(NA_character_, n)
      full[setdiff(seq_len(n), missing)] <- groups
      factor(full, levels = as.character(model@Data$groupNames))
    },

    .personAnswered = function(model) !is.na(private$.personGroups(model)),

    .thetaScores = function(fitted_model, method, rows) {
      theta <- private$.thetaScoresSingle(fitted_model, method, rows)
      if (!is.null(theta))
        theta[!private$.personAnswered(fitted_model)] <- NA_real_
      theta
    },

    .expectedForPersons = function(model, theta, known, fun) {
      values <- rep(NA_real_, length(theta))
      persons <- private$.personGroups(model)
      gm <- private$.groupModels(model)
      for (g in names(gm)) {
        idx <- which(known & !is.na(persons) & persons == g)
        if (length(idx) > 0)
          values[idx] <- tryCatch(as.numeric(fun(gm[[g]], theta[idx])), error = function(e) NA_real_)
      }
      values
    },

    .pfObject = function(fitted_model, stat) {
      key <- paste0("groups|", stat)
      if (is.null(private$.pfCache[[key]])) {
        persons <- private$.personGroups(fitted_model)
        gm <- private$.groupModels(fitted_model)
        objects <- lapply(gm, function(m) tryCatch(private$.pfCompute(m, stat), error = function(e) NULL))
        result <- if (any(vapply(objects, is.null, TRUE))) list(failed = TRUE) else {
          scores <- rep(NA_real_, length(persons))
          for (g in names(gm))
            scores[which(persons == g)] <- objects[[g]]$scores
          list(scores = scores, objects = objects, persons = persons)
        }
        private$.pfCache[[key]] <- result
      }
      if (isTRUE(private$.pfCache[[key]]$failed)) NULL else private$.pfCache[[key]]
    },

    .aberrantFlags = function(object, rule, fitted_model = NULL) {
      gm <- private$.groupModels(fitted_model)
      flags <- rep(NA_integer_, length(object$scores))
      cutoffs <- numeric()
      for (g in names(gm)) {
        found <- private$.aberrantFlagsOne(object$objects[[g]], rule, gm[[g]])
        if (is.null(found))
          return(NULL)
        flags[which(object$persons == g)] <- found$flags
        cutoffs[g] <- found$cutoff
      }
      list(flags = flags, cutoff = cutoffs)
    },

    .imageNames = c("ccc_plot", "icc_plot", "iic_plot", "tcc_plot", "tic_plot",
                    "rxx_plot", "infoloss_plot", "theta_plot", "itemfit_plot",
                    "testfit_plot", "prf_plot", "ab_plot", "wright_plot", "guttman_plot",
                    "distractor_plot", "guess_plot", "test_fit_curve_plot", "catfit_plot", "modal_plot",
                    "dif_plot_img", "dtf_plot_img"),

    .itemsReady = function() {
      items <- self$options$items
      !is.null(items) && length(items) >= 2 && private$.groupsReady()
    },

    .declareRows = function() {
      res   <- private$.res()
      opts  <- self$options
      items <- private$.asChr(opts$items)

      selected_fit <- private$.asChr(opts$fit)
      for (key in names(private$.fitLabels)) {
        if (key %in% selected_fit)
          res$ModelFit$addRow(rowKey = key,
                              values = list(Index = private$.fitLabels[[key]]))
      }

      selected_itemfit <- private$.itemFitDisplayStats()
      private$.eachGroup(function(g, gm) {
        for (item in private$.fitItemNames()) {
          for (k in seq_along(selected_itemfit)) {
            res$ItemFit$addRow(
              rowKey = private$.itemFitRowKey(item, selected_itemfit[k]),
              values = private$.itemFitLabelValues(item, k, selected_itemfit[k]))
          }
        }
      })

      for (item in items) for (g in private$.groupLevels()) {
        res$Coefs$addRow(rowKey = private$.gKey(item, g), values = list(item = item, group = g))
        if (private$.limitsWanted())
          res$Coefs$addRow(rowKey = private$.coefCIRowKey(private$.gKey(item, g)), values = list(item = item, group = g))
      }
      plan_ <- private$.difPlan()
      for (name_ in c(if (isTRUE(plan_$second)) "CoefsC", if (isTRUE(plan_$third)) "CoefsA"))
        for (item in items) for (g in private$.groupLevels()) {
          res[[name_]]$addRow(rowKey = private$.gKey(item, g), values = list(item = item, group = g))
          if (private$.limitsWanted())
            res[[name_]]$addRow(rowKey = private$.coefCIRowKey(private$.gKey(item, g)), values = list(item = item, group = g))
        }

      for (item in items) for (g in private$.groupLevels())
        res$Loadings$addRow(rowKey = private$.gKey(item, g), values = list(item = item, group = g))

      if (private$.parsTest()) {
        res$WaldTest$addRow(rowKey = "W",  values = list(stat = "W"))
        res$WaldTest$addRow(rowKey = "df", values = list(stat = "df"))
        res$WaldTest$addRow(rowKey = "p",  values = list(stat = "p"))
      }

      for (g in private$.groupLevels())
        res$LatentPars$addRow(rowKey = private$.gKey("mean", g), values = list(name = private$.latentLabels[["mean"]], group = g))
      for (g in private$.groupLevels())
        res$LatentPars$addRow(rowKey = private$.gKey("var", g), values = list(name = private$.latentLabels[["var"]], group = g))

      for (g in private$.groupLevels()) {
        res$AreaInfo$addRow(rowKey = private$.gKey("Selected", g),   values = list(row = "Selected", group = g))
        res$AreaInfo$addRow(rowKey = private$.gKey("Total", g),      values = list(row = "Total", group = g))
        res$AreaInfo$addRow(rowKey = private$.gKey("Proportion", g), values = list(row = "%", group = g))
      }

      private$.eachGroup(function(g, gm) {
        for (test in private$.ldTests) {
          if (!isTRUE(opts[[test$option]]))
            next
          table <- res[[test$table]]
          for (k in seq_along(items))
            table$addColumn(name = paste0("v", k), title = items[k], type = "number", format = "zto")
          for (item in items) {
            keys <- private$.ldRowKeys(item)
            table$addRow(rowKey = keys[1], values = list(row = item, stat = test$label))
            table$addRow(rowKey = keys[2], values = list(row = item, stat = "df"))
            table$addRow(rowKey = keys[3], values = list(row = item, stat = "p"))
          }
        }
        if (private$.ldAny()) {
          for (k in seq_along(items))
            res$LDCorr$addColumn(name = paste0("v", k), title = items[k], type = "number", format = "zto")
          for (item in items)
            res$LDCorr$addRow(rowKey = item, values = list(row = item))
        }
      })
      private$.difDeclare()
      private$.declareEffect()
      private$.declareRmsd()
      private$.declareDTF()

      for (key in private$.relFitSelected())
        res$RelativeFit$addRow(rowKey = key, values = list(Index = private$.relFitLabels[[key]]))

      if (!identical(as.character(opts$altitemtype), "none") && private$.altNested()) {
        for (key in private$.compKeys())
          res$ModelComparison$addRow(rowKey = key, values = list(Index = private$.compLabels[[key]]))
      }

      if (!is.na(private$.nnBase()) && is.null(private$.nnProblem())) {
        res$NonNestedComparison$addRow(rowKey = "omega", values = list(Statistic = "ω²"))
        res$NonNestedComparison$addRow(rowKey = "lrt_a", values = list(Statistic = "LRT"))
        res$NonNestedComparison$addRow(rowKey = "lrt_b", values = list(Statistic = "LRT"))
        res$NonNestedComparison$addRow(rowKey = "rho",   values = list(Statistic = private$.rhoLabel))
      }
    },

    .refreshItemFitLabels = function() {
      if (!private$.itemsReady())
        return()
      stats <- private$.itemFitDisplayStats()
      private$.eachGroup(function(g, gm) {
        table <- private$.res()$ItemFit
        for (item in private$.fitItemNames()) {
          for (k in seq_along(stats)) {
            table$setRow(rowKey = private$.itemFitRowKey(item, stats[k]),
                         values = private$.itemFitLabelValues(item, k, stats[k]))
          }
        }
      })
    },

    .scoringKeySingle = function() {
      if (!private$.nested())
        return(NULL)
      private$.keyResult()
    },

    .computeScoringKeySingle = function() {
      items <- private$.asChr(self$options$items)
      read  <- private$.keyValues()
      if (length(read$bad) > 0)
        return(list(problem = sprintf(
          "The scoring key cannot be used: the correct answer of %s is neither a number nor a letter.",
          private$.listItems(read$bad))))
      if (length(read$empty) > 0)
        return(list(problem = sprintf(
          "The scoring key cannot be used: there is no correct answer for %s. Fill in the table \"Scoring key\".",
          private$.listItems(read$empty))))

      data  <- private$.rawData()
      if (nrow(data) == 0L)
        return(list(key = unname(read$values), letters = read$letters))
      cats  <- lapply(seq_along(items), function(i) sort(unique(data[!is.na(data[, i]), i])))
      few   <- if (private$.nested()) items[lengths(cats) < 3] else character()
      if (length(few) > 0)
        return(list(problem = sprintf(
          paste0("Nested logistic models need at least three response categories for every item, ",
                 "the correct answer and two or more incorrect ones. %s %s fewer."),
          private$.listItems(few), if (length(few) == 1) "has" else "have")))
      key <- unname(read$values)
      absent <- items[!vapply(seq_along(items), function(i) key[i] %in% cats[[i]], TRUE)]
      if (length(absent) > 0)
        return(list(problem = sprintf(
          paste0("The scoring key cannot be used: the correct answer of %s is not one of the responses ",
                 "to the item (the answers are the codes of the responses in the data; letters are ",
                 "A = 1, B = 2, ...)."),
          private$.listItems(absent))))
      list(key = key, letters = read$letters)
    },

    .keySignatureSingle = function() {
      if (!private$.keyed())
        return("-")
      values <- private$.keyValues()$values
      paste("key", private$.hashText(paste(names(values), values, sep = "=", collapse = "/")))
    },

    .latentWanted = function() {
      TRUE
    },

    .fillCoefsOne = function(fitted_model, compute = FALSE, mg = fitted_model) {
      if (private$.coefsDone)
        return()

      table    <- private$.coefsEl()
      itemtype <- private$.type()

      use_irtpars <- private$.useIRTpars()

      coef_results <- mirt::coef(fitted_model, simplify = TRUE, IRTpars = use_irtpars)

      if (!is.null(coef_results$items)) {
        items_coef <- coef_results$items
        coef_item_names <- rownames(items_coef)
        all_param_names <- colnames(items_coef)
        get_value <- function(i, param) items_coef[i, param]
        item_params <- function(i) all_param_names[!is.na(items_coef[i, ])]
      } else {
        coef_list <- mirt::coef(fitted_model, simplify = FALSE, IRTpars = use_irtpars)
        coef_item_names <- names(coef_list)[1:(length(coef_list) - 2)]
        all_param_names <- unique(unlist(lapply(coef_list[coef_item_names], names)))
        get_value <- function(i, param) {
          item_coef <- coef_list[[coef_item_names[i]]]
          ifelse(param %in% names(item_coef), item_coef[[param]], NA)
        }
        item_params <- function(i) names(coef_list[[coef_item_names[i]]])
      }

      slope <- private$.slopeIntercept()

      if (identical(itemtype, "Rasch") && any(grepl("^[bd][0-9]+$", all_param_names))) {
        steps <- grep("^[bd][1-9][0-9]*$", all_param_names, value = TRUE)
        slope_col <- intersect(c("a1", "a"), all_param_names)[1]
        param_names <- c(if (private$.commonSlope("Rasch") && !is.na(slope_col)) slope_col, steps)
        display_names <- param_names
      } else if (itemtype %in% c("Rasch", "2PL", "3PL", "3PLu", "4PL", "5PL")) {
        columns <- private$.logisticColumns(itemtype, slope)
        param_names   <- columns$raw
        display_names <- columns$shown
      } else if (itemtype %in% private$.nestedTypes) {
        layout <- private$.nestedLayout(itemtype, slope, lapply(seq_along(coef_item_names), item_params))
        param_names   <- layout$names
        display_names <- layout$titles
      } else if (itemtype == "gpcmIRT") {
        param_names <- all_param_names
        display_names <- all_param_names
        c_index <- which(param_names == "c")
        if (length(c_index) > 0) {
          param_names <- param_names[-c_index]
          display_names <- display_names[-c_index]
        }
      } else if (itemtype %in% c("rsm", "gum")) {
        param_names <- setdiff(all_param_names, "a1")
        display_names <- param_names
      } else {
        param_names <- all_param_names
        display_names <- all_param_names
      }

      if (itemtype %in% c("gpcmIRT", "pcm") && slope && !isTRUE(self$options$show_ak)) {
        param_names   <- param_names[!grepl("^ak[0-9]+$", param_names)]
        display_names <- param_names
      }

      nested <- itemtype %in% private$.nestedTypes
      if (!nested) {
        names(display_names) <- param_names
        param_names   <- intersect(param_names, all_param_names)
        display_names <- private$.coefTitles(itemtype, display_names[param_names], slope)
      }
      cell_param  <- if (nested) layout$param else function(i, column) column
      cell_marked <- if (nested) layout$marked else function(i, column) FALSE

      for (i in seq_along(param_names)) {
        if (is.null(table$columns[[param_names[i]]])) {
          table$addColumn(
            name = param_names[i],
            title = display_names[i],
            type = "number",
            format = "zto"
          )
        }
      }

      extra_columns <- list()
      extra_note    <- NULL
      if (private$.genDifficultyWanted()) {
        difficulty <- tryCatch(as.numeric(mirt::gen.difficulty(fitted_model)),
                               error = function(e) NULL)
        if (is.null(difficulty) || length(difficulty) != length(coef_item_names))
          extra_note <- "The generalized difficulty could not be computed for the selected model and items."
        else
          extra_columns$gen_difficulty <- list(
            title  = if (identical(itemtype, "nominal")) "c" else "b",
            values = difficulty)
      }
      if (private$.idealLocationWanted()) {
        location <- tryCatch(vapply(seq_along(coef_item_names), function(i) {
          -get_value(i, "d") / get_value(i, "a1")
        }, 0), error = function(e) NULL)
        if (is.null(location))
          extra_note <- "The ideal point location could not be computed for the selected model and items."
        else
          extra_columns$ideal_location <- list(title = "\u03b4",
                                               values = ifelse(is.finite(location), location, NA_real_))
      }
      for (name in names(extra_columns)) {
        if (is.null(table$columns[[name]]))
          table$addColumn(name = name, title = extra_columns[[name]]$title,
                          type = "number", format = "zto")
      }
      table$setNote("extra", extra_note)
      table$setNote("nested", NULL)
      table$setNote("envelope", if (private$.ciWanted() && private$.noEnvelope())
        paste0("The plots have no confidence envelopes for this model: mirt takes too long to compute them."))

      ci_items <- NULL
      ci_rows  <- FALSE
      final    <- TRUE
      show_se <- private$.seWanted()
      if (private$.limitsWanted()) {
        se_state <- if (compute) private$.getSEModel(mg) else
          private$.stateOf(private$.seHolder())
        if (is.null(se_state)) {
          ci_rows <- TRUE
          final   <- FALSE
        } else if (identical(se_state$status, "ok")) {
          ci_rows  <- TRUE
          ci_items <- if (show_se) private$.seCoefs(se_state$model) else private$.ciCoefs(se_state$model, private$.ciLevel())
        }
      }
      private$.syncCoefRows(coef_item_names, ci_rows)
      n_no_limits <- 0

      for (i in seq_along(coef_item_names)) {
        item <- coef_item_names[i]
        row_values <- list(item = item, group = private$.gview)
        for (column in param_names) {
          param <- cell_param(i, column)
          row_values[[column]] <- if (is.na(param)) "" else {
            value <- private$.coefValue(get_value(i, param), param)
            if (cell_marked(i, column) && !is.na(value)) private$.italic(private$.fmtNumber(value)) else value
          }
        }
        for (name in names(extra_columns))
          row_values[[name]] <- extra_columns[[name]]$values[i]

        if (ci_rows && !is.null(ci_items)) {
          ci_item   <- ci_items[[item]]
          ci_values <- list(item = item, group = private$.gview)
          for (column in param_names) {
            param  <- cell_param(i, column)
            marked <- !is.na(param) && cell_marked(i, column)
            text <- ""
            if (!is.na(param) && is.matrix(ci_item) && nrow(ci_item) == (if (show_se) 2 else 3) && param %in% colnames(ci_item) &&
                !is.na(ci_item[1, param])) {
              lower <- ci_item[2, param]
              upper <- if (show_se) lower else ci_item[3, param]
              if ((is.na(lower) && is.na(upper)) || (show_se && lower < 1e-10) ||
                  (!show_se && !is.na(lower) && !is.na(upper) && abs(upper - lower) < 1e-10)) {
                n_no_limits <- n_no_limits + 1
              } else {
                text <- if (show_se) paste0("(", private$.fmtNumber(lower), ")") else private$.ciText(lower, upper)
                estimate <- get_value(i, param)
                if (!is.na(estimate))
                  row_values[[column]] <- private$.centredEstimate(
                    private$.coefValue(estimate, param), text, marked)
                if (marked)
                  text <- private$.italic(text)
              }
            }
            ci_values[[column]] <- text
          }
          table$setRow(rowKey = private$.coefCIRowKey(private$.gKey(item, private$.gview)), values = ci_values)
        }
        table$setRow(rowKey = private$.gKey(item, private$.gview), values = row_values)
      }

      private$.coefsEl()$setNote(
        "ci_fixed",
        if (n_no_limits > 0)
          paste0("No ", if (show_se) "standard errors" else "confidence limits", " are shown for parameters that are fixed ",
                 "or whose standard error could not be computed.")
        else NULL)

      if (final)
        private$.coefsDone <- TRUE
    },

    .fillItemFitOne = function(fitted_model, compute = TRUE) {
      table <- private$.res()$ItemFit
      stats <- private$.itemFitDisplayStats()
      items <- private$.fitItemNames()
      all_items <- private$.asChr(self$options$items)

      if (length(stats) == 0)
        return()

      failed  <- private$.itemFitFailed()
      state   <- private$.stateOf(private$.res()$ItemFit)
      cached  <- state$results
      results <- if (is.list(cached)) cached else list()
      dirty   <- FALSE

      seed    <- private$.seedValue()
      pv_seed <- state$pvSeed
      has_pv  <- !is.null(results$PV_Q1) || "PV_Q1" %in% failed
      pv_changed <- has_pv && !identical(pv_seed, seed)
      if (pv_changed && compute) {
        results$PV_Q1 <- NULL
        failed  <- setdiff(failed, "PV_Q1")
        pv_seed <- NULL
        dirty   <- TRUE
      }

      needed <- stats[vapply(stats, function(stat) {
        if (pv_changed && identical(stat, "PV_Q1"))
          return(TRUE)
        any(vapply(items, function(item) {
          private$.needsValue(table, private$.itemFitRowKey(item, stat), "value")
        }, logical(1)))
      }, logical(1))]

      mirt_stats <- setdiff(unique(unname(private$.itemFitMirtStat[needed])), failed)

      for (mirt_stat in mirt_stats) {
        targets <- needed[unname(private$.itemFitMirtStat[needed]) == mirt_stat]

        fit_stats <- results[[mirt_stat]]
        if (!compute && (is.null(fit_stats) || (pv_changed && identical(mirt_stat, "PV_Q1"))))
          next
        if (is.null(fit_stats)) {
          computed <- tryCatch(private$.computeItemFit(fitted_model, mirt_stat),
                               error = function(e) NULL)
          fit_stats <- if (is.null(computed)) NULL else as.data.frame(computed)
          from_cache <- FALSE
        } else {
          from_cache <- TRUE
        }

        wanted_columns <- unlist(lapply(targets, function(stat) {
          private$.itemFitColumns[[stat]]$value
        }))
        fit_rows <- if (is.null(fit_stats)) NULL else private$.itemFitRowItems(fit_stats, all_items)

        if (is.null(fit_stats) || nrow(fit_stats) == 0 ||
            !all(wanted_columns %in% colnames(fit_stats)) ||
            is.null(fit_rows)) {
          failed <- c(failed, mirt_stat)
          if (identical(mirt_stat, "PV_Q1"))
            pv_seed <- seed
          dirty  <- TRUE
          next
        }

        if (!from_cache) {
          results[[mirt_stat]] <- fit_stats
          if (identical(mirt_stat, "PV_Q1"))
            pv_seed <- seed
          dirty <- TRUE
        }

        for (i in seq_along(fit_rows)) {
          item <- fit_rows[i]
          if (!(item %in% items))
            next
          for (stat in targets) {
            cols <- private$.itemFitColumns[[stat]]
            get_col <- function(name) {
              if (is.null(cols[[name]]) || !(cols[[name]] %in% colnames(fit_stats)))
                return("")
              fit_stats[i, cols[[name]]]
            }
            table$setRow(
              rowKey = private$.itemFitRowKey(item, stat),
              values = private$.tidyValues(list(
                value = fit_stats[i, cols$value],
                df = get_col("df"),
                p = get_col("p"),
                rmsea = get_col("rmsea")
              ))
            )
          }
        }
      }

      if (dirty)
        table$setState(list(failed = failed, results = results, pvSeed = pv_seed))
    },

    .fillLocalDependenceOne = function(fitted_model) {
      items <- private$.asChr(self$options$items)
      n <- length(items)

      for (test in private$.ldTests) {
        table <- private$.res()[[test$table]]
        if (!isTRUE(self$options[[test$option]]) || isTRUE(private$.stateOf(table)$done))
          next

        raw <- tryCatch(suppressWarnings(suppressMessages(
          do.call(mirt::residuals, c(list(fitted_model, type = test$type, df.p = TRUE,
                                          p.adjust = private$.pAdjust(self$options$ld_adjust),
                                          verbose = FALSE), private$.densityArgs())))),
          error = function(e) e)
        stat <- if (inherits(raw, "error")) NULL else raw[[test$type]]
        if (is.null(stat) || !is.matrix(stat) || nrow(stat) != n || ncol(stat) != n || is.null(raw$df.p)) {
          message <- if (inherits(raw, "error")) sub("[[:space:]]+$", "", conditionMessage(raw)) else "unexpected result"
          table$setState(list(done = TRUE,
                              failed = sprintf("The test could not be computed for the selected model and items (mirt: %s).",
                                               message)))
          next
        }
        stat <- unclass(stat)
        dfp  <- unclass(raw$df.p)

        for (i in seq_len(n)) {
          keys <- private$.ldRowKeys(items[i])
          rows <- list(list(row = items[i], stat = test$label),
                       list(row = items[i], stat = "df"),
                       list(row = items[i], stat = "p"))
          for (j in seq_len(n)) {
            cell <- paste0("v", j)
            if (i == j) {
              rows[[1]][[cell]] <- "—"; rows[[2]][[cell]] <- ""; rows[[3]][[cell]] <- ""
            } else if (i > j) {
              rows[[1]][[cell]] <- private$.tidyValues(list(v = stat[i, j]))$v
              rows[[2]][[cell]] <- dfp[i, j]
              rows[[3]][[cell]] <- private$.fmtP(dfp[j, i])
            } else {
              for (k in 1:3) rows[[k]][[cell]] <- ""
            }
          }
          for (k in 1:3)
            table$setRow(rowKey = keys[k], values = rows[[k]])
        }
        table$setState(list(done = TRUE, cramer = t(stat)))
      }

      private$.fillLDCorrelations(items, fitted_model)
    },

    .nnProblemSingle = function() {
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

    .thetaScoresSingle = function(fitted_model, method, rows) {
      if (private$.unipolar() && identical(method, "WML"))
        return(NULL)
      args <- c(list(fitted_model, method = if (identical(method, "WML")) "WLE" else method),
                if (identical(method, "EAP")) private$.densityArgs())
      theta <- tryCatch(as.numeric(do.call(mirt::fscores, args)),
                        error = function(e) NULL)
      if (is.null(theta) || length(theta) != length(rows))
        return(NULL)
      theta[!is.finite(theta)] <- NA_real_
      theta
    },

    .aberrantFlagsOne = function(object, rule, fitted_model = NULL) {
      pf <- object$pf
      pf$Matrix <- as.data.frame(pf$Matrix)
      args <- if (identical(rule$kind, "user")) list(UDlvl = rule$cutoff) else list(Blvl = rule$level)
      source <- pf
      if (private$.parsCalibrated()) {
        grid <- stats::qnorm((seq_len(2000) - 0.5) / 2000)
        simulated <- tryCatch(private$.withFixedSeed(
          suppressWarnings(suppressMessages(mirt::simdata(model = fitted_model, Theta = matrix(grid, ncol = 1), mins = 0))),
          seed = private$.seedValue()), error = function(e) NULL)
        if (is.null(simulated))
          return(NULL)
        source$Matrix  <- matrix(as.numeric(simulated), nrow = 2000, dimnames = list(NULL, colnames(pf$Matrix)))
        source$Ability <- grid
        args <- c(args, list(ModelFit = "Parametric"))
      }
      flagged <- tryCatch(private$.withFixedSeed({
        cut <- do.call(getExportedValue("PerFit", "cutoff"), c(list(x = source), args))
        getExportedValue("PerFit", "flagged.resp")(pf, cutoff.obj = cut, scores = FALSE)
      }, seed = private$.seedValue()), error = function(e) NULL)
      if (is.null(flagged))
        return(NULL)
      ids   <- as.integer(flagged$PFSscores[, "FlaggedID"])
      flags <- ifelse(is.na(object$scores), NA_integer_, 0L)
      flags[object$keep[ids]] <- 1L
      list(flags = flags, cutoff = flagged$Cutoff.lst$Cutoff)
    },

    .envelopeModelSingle = function() {
      if (!private$.ciWanted())
        return(NULL)
      if (private$.noEnvelope())
        return(NULL)
      state <- private$.stateOf(private$.res()$seModelState)
      if (is.null(state) || !identical(state$status, "ok"))
        return(NULL)
      state$model
    },

    .ggGroupCount = function() {
      group <- private$.ggOption("group")
      if (is.null(group) || !length(group)) return(1L)
      model <- tryCatch(private$.stateOf(private$.res()$modelState)$model, error = function(e) NULL)
      if (inherits(model, "MultipleGroupClass")) return(length(model@Data$groupNames))
      g <- tryCatch(private$.groupRaw(), error = function(e) NULL)
      n <- if (is.factor(g)) nlevels(g) else 0L
      if (n >= 2L) n else 2L
    },

    .computeEmpiricalBoundsSingle = function(model, method = private$.empMethod()) {
      if (identical(method, "eap"))
        return(private$.computeEapBounds(model))
      data <- as.matrix(model@Data$data)
      storage.mode(data) <- "numeric"
      n_items <- ncol(data)
      grid <- if (private$.unipolar()) private$.thetaGrid(c(0.001, 100), 3001) else seq(-15, 15, length.out = 3001)
      if (private$.nested()) {
        key <- private$.mirtKey()$key
        if (is.null(key))
          return(NULL)
        E <- private$.correctProb(model, seq_len(n_items), grid)
        scores <- (data == matrix(key, nrow(data), n_items, byrow = TRUE)) * 1
      } else {
        E <- mirt::expected.test(model, private$.mapTheta(grid), mins = FALSE, individual = TRUE)
        scores <- sweep(data, 2, apply(data, 2, min, na.rm = TRUE))
      }
      highest <- if (private$.nested()) rep(1, n_items)
                 else tryCatch(pmax(as.numeric(mirt::extract.mirt(model, "K")) - 1, 1),
                               error = function(e) apply(scores, 2, max, na.rm = TRUE))
      missing <- is.na(scores)
      pattern <- apply(missing, 1, function(row) paste(as.integer(row), collapse = ""))
      lower <- Inf
      upper <- -Inf
      for (p in unique(pattern)) {
        rows <- which(pattern == p)
        answered <- !missing[rows[1], ]
        if (!any(answered))
          next
        total <- rowSums(scores[rows, answered, drop = FALSE])
        curve <- rowSums(E[, answered, drop = FALSE])
        invert <- function(s) suppressWarnings(stats::approx(curve, grid, xout = s, ties = "ordered")$y)
        low <- min(total)
        high <- max(total)
        top <- sum(highest[answered])
        clip <- min(private$.empClip(), top / 2)
        adjust <- function(s) min(max(s, clip), top - clip)
        low <- adjust(low)
        high <- adjust(high)
        tolerance <- 1e-4
        low_limit <- if (low <= curve[1] + tolerance) -Inf else { v <- invert(low); if (is.na(v)) -Inf else v }
        high_limit <- if (high >= curve[length(curve)] - tolerance) Inf else { v <- invert(high); if (is.na(v)) Inf else v }
        lower <- min(lower, low_limit)
        upper <- max(upper, high_limit)
      }
      if (!is.finite(lower) && !is.finite(upper))
        return(NULL)
      c(lower, upper)
    },

    .itemLocationsSingle = function(model) {
      m <- private$.mdMap()
      if (!is.null(m))
        return(data.frame(item = colnames(model@Data$data), a = m$a, b = m$b, stringsAsFactors = FALSE))
      items <- colnames(model@Data$data)
      K <- tryCatch(mirt::extract.mirt(model, "K"), error = function(e) NULL)
      if (is.null(K) || length(K) != length(items))
        return(NULL)
      if (private$.nested()) {
        cf <- tryCatch(mirt::coef(model, IRTpars = TRUE, simplify = TRUE)$items, error = function(e) NULL)
        if (is.null(cf) || !all(c("a", "b") %in% colnames(cf)) || !all(items %in% rownames(cf)))
          return(NULL)
        return(data.frame(item = items, a = as.numeric(cf[items, "a"]), b = as.numeric(cf[items, "b"]),
                          stringsAsFactors = FALSE))
      }
      b <- NULL
      if (all(K == 2) && private$.type() %in% c("Rasch", "2PL", "3PL", "3PLu", "4PL", "5PL")) {
        cf <- tryCatch(mirt::coef(model, IRTpars = TRUE, simplify = TRUE)$items, error = function(e) NULL)
        if (!is.null(cf) && "b" %in% colnames(cf))
          b <- stats::setNames(as.numeric(cf[, "b"]), rownames(cf))
      } else {
        b <- tryCatch(mirt::gen.difficulty(model), error = function(e) NULL)
        if (is.null(b))
          b <- tryCatch(mirt::gen.difficulty(model, type = "mean"), error = function(e) NULL)
      }
      values <- tryCatch(mirt::mod2values(model), error = function(e) NULL)
      if (is.null(b) || is.null(values))
        return(NULL)
      a <- stats::setNames(values$value[values$name == "a1"], values$item[values$name == "a1"])
      if (!all(items %in% names(b)) || !all(items %in% names(a)))
        return(NULL)
      data.frame(item = items, a = as.numeric(a[items]), b = as.numeric(b[items]), stringsAsFactors = FALSE)
    },

    .scoredDataSingle = function() {
      data <- private$.rawData()
      key  <- tryCatch(private$.keyResult(), error = function(e) NULL)
      if (is.null(key) || !is.null(key$problem) || is.null(key$key))
        return(NULL)
      key <- key$key
      if (length(key) != ncol(data))
        return(NULL)
      scored <- tryCatch(mirt::key2binary(data, key), error = function(e) NULL)
      if (is.null(scored))
        return(NULL)
      scored <- as.matrix(scored)
      storage.mode(scored) <- "numeric"
      colnames(scored) <- colnames(data)
      scored
    },

    .tic_plotSingle = function(image_tic, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      private$.gg_tic(plotData)
    },

    .rxx_plotSingle = function(image_rxx, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      private$.gg_rxx(plotData)
    },

    .infoLossDataSingle = function(model) {
      range <- private$.plotRange(draw = FALSE)
      if (is.null(range))
        return(list(error = "The lower limit of the latent distribution range for plots must be smaller than the upper limit."))

      n_items <- length(private$.asChr(self$options$items))
      remove  <- private$.chosenIndices(self$options$loss_items)
      if (length(remove) == 0)
        return(list(error = "Select the items to remove in \"Items to remove\"."))
      keep <- setdiff(seq_len(n_items), remove)
      if (length(keep) == 0)
        return(list(error = "At least one item must remain. Remove fewer items."))

      theta     <- matrix(private$.thetaGrid(range, if (private$.unipolar()) 151 else 1001))
      info_all  <- mirt::testinfo(model, theta)
      info_kept <- mirt::testinfo(model, theta, which.items = keep)
      list(theta = theta, loss = info_kept - info_all)
    },

    .infoloss_plotSingle = function(image_infoloss, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      private$.gg_infoloss(plotData)
    },

    .guttman_plotOne = function(image_guttman, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (!private$.needPackages("ggplot2")) return(TRUE)
      loc <- private$.itemLocations(plotData)
      range <- private$.dataRange(plotData)
      theta <- seq(range[1], range[2], length.out = 300)
      nested <- private$.nested()
      expected <- tryCatch(
        if (nested) private$.correctProb(plotData, seq_len(ncol(plotData@Data$data)), theta)
        else mirt::expected.test(plotData, private$.mapTheta(theta), individual = TRUE, mins = TRUE),
        error = function(e) NULL)
      if (is.null(loc) || is.null(expected) || ncol(expected) != nrow(loc) || !any(is.finite(loc$b))) {
        private$.drawMessage("Not available", "The Guttman scalogram could not be drawn for the selected model and data.")
        return(TRUE)
      }
      if (nested) {
        low <- 0
        high <- 1
      } else {
        K <- mirt::extract.mirt(plotData, "K")
        mins <- plotData@Data$mins
        low <- min(mins)
        high <- max(mins + K - 1)
      }

      keep <- is.finite(loc$b)
      loc <- loc[keep, , drop = FALSE]
      expected <- expected[, keep, drop = FALSE]
      ordering <- order(loc$b)
      loc <- loc[ordering, , drop = FALSE]
      expected <- expected[, ordering, drop = FALSE]
      n_items <- nrow(loc)
      across <- seq(1, n_items, length.out = max(2, 400))
      smooth <- t(apply(expected, 1, function(row) {
        if (n_items == 1) return(rep(row, length(across)))
        pmin(pmax(stats::splinefun(seq_len(n_items), row, method = "monoH.FC")(across), low), high)
      }))
      cells <- data.frame(x = rep(across, each = length(theta)),
                          theta = rep(theta, length(across)),
                          expected = as.vector(smooth))
      if (n_items == 1)
        cells$x <- rep(seq(0.5, 1.5, length.out = length(across)), each = length(theta))
      labels <- sprintf("%.2f\n%s", loc$b, loc$item)
      widest <- max(nchar(c(sprintf("%.2f", loc$b), as.character(loc$item))))
      dodge <- min(4L, max(1L, as.integer(ceiling(widest * 10.8 / 34))))

      halves <- if (high - low >= 1) seq(low + 0.5, high - 0.5, by = 1) else numeric(0)
      zones <- if (length(halves) > 0)
        list(do.call(ggplot2::geom_contour,
                     c(list(mapping = ggplot2::aes(x = x, y = theta, z = expected), data = cells, breaks = halves,
                            colour = "#1B1B1B", alpha = 0.45, inherit.aes = FALSE), private$.lineWidth(0.35))))
      else list()

      scale <- function(guide) ggplot2::scale_fill_gradientn(
        colours = private$.guttmanPalette(), limits = c(low, high),
        breaks = if (high - low <= 8) seq(low, high) else ggplot2::waiver(),
        name = "Expected item score", guide = guide)
      plot <- function(guide) ggplot2::ggplot(cells, ggplot2::aes(x = x, y = theta, fill = expected)) +
        ggplot2::geom_raster(interpolate = TRUE) +
        zones +
        scale(guide) +
        ggplot2::scale_x_continuous(breaks = if (n_items == 1) 1 else seq_len(n_items), labels = labels, expand = c(0, 0),
                                    guide = ggplot2::guide_axis(n.dodge = dodge)) +
        ggplot2::scale_y_continuous(expand = c(0, 0)) +
        ggplot2::labs(x = bquote(.(private$.supMD(quote(italic(b)))) ~ "(Item)"), y = private$.supMD(quote(theta))) +
        private$.ggTheme(legend = TRUE) +
        ggplot2::theme(axis.text.x = ggplot2::element_text(size = 16, colour = "black", lineheight = 0.95),
                       legend.key.width = grid::unit(2.4, "cm"),
                       legend.title.position = "left", legend.title = ggplot2::element_text(size = 16, vjust = 1),
                       plot.margin = ggplot2::margin(8, max(14, widest * 5.8), 8, max(48, widest * 5.8)))
      framed <- tryCatch(suppressWarnings(ggplot2::guide_colourbar(
        frame.colour = "black", frame.linewidth = 0.6, ticks.colour = "black")), error = function(e) NULL)
      drawn <- !is.null(framed) && !inherits(try(suppressWarnings(print(plot(framed))), silent = TRUE), "try-error")
      if (!drawn)
        print(plot(ggplot2::guide_colourbar()))
      TRUE
    }
  ))
)

jamirtFinalize(IRTDIFClass)
