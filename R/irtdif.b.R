IRTDIFClass <- R6::R6Class(
  "IRTDIFClass",
  inherit = IRTDIFBase,
  private = list(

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
        key <- tryCatch(private$.res()$modelState$state$scoringKey, error = function(e) NULL)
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
      state <- tryCatch(private$.res()$modelState$state, error = function(e) NULL)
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
      state <- tryCatch(private$.res()$modelState$state, error = function(e) NULL)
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
      cached <- holder$state
      if (!is.null(cached))
        return(cached)
      private$.modelRefitted <- TRUE
      invalid <- function(text) {
        value <- list(status = "invalid", model = NULL, message = text)
        holder$setState(value)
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
      holder$setState(value)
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


    .difScheme = function(plan) {
      paste0(if (plan$scheme == "add") "Forward" else "Backward", if (plan$sequential) " sequential" else "", " testing")
    },

    .difRuleLabel = c(AIC = "the Akaike Information Criterion", SABIC = "the sample size adjusted Bayesian Information Criterion",
                      HQ = "the Hannan-Quinn Information Criterion", BIC = "the Bayesian Information Criterion",
                      lrt_p = "the p-value of the likelihood ratio test", wald_p = "the p-value of the Wald test"),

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
        table$setNote("scheme", NULL)
      } else {
        table$setNote("scheme", NULL)
      }
      if (any(vapply(dif$rows, function(r) identical(r$test, "LRT"), TRUE)))
        table$setNote("delta", NULL)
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

    .ciCoefs = function(model, level) {
      cl <- tryCatch(
        mirt::coef(model, simplify = FALSE, IRTpars = private$.useIRTpars(), CI = level / 100),
        error = function(e) NULL)
      if (is.null(cl))
        return(NULL)
      g <- private$.gview
      if (!is.null(g) && g %in% names(cl))
        cl <- cl[[g]]
      cl[setdiff(names(cl), "GroupPars")]
    },

    .seCoefs = function(model) {
      cl <- tryCatch(
        mirt::coef(model, simplify = FALSE, IRTpars = private$.useIRTpars(), printSE = TRUE),
        error = function(e) NULL)
      if (is.null(cl))
        return(NULL)
      g <- private$.gview
      if (!is.null(g) && g %in% names(cl))
        cl <- cl[[g]]
      cl[setdiff(names(cl), "GroupPars")]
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
      table$setNote("flag", NULL)
    },

    .fillCoefsExtraFromCache = function() {
      state <- private$.res()$modelState$state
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
        table$setNote("latent", NULL)
      } else {
        table$setNote("latent", NULL)
      }
    },

    .fillLoadings = function(fitted_model) {
      table <- private$.res()$Loadings
      items <- private$.asChr(self$options$items)
      groups <- private$.groupLevels()
      if (!isTRUE(self$options$std_loadings) || isTRUE(table$state$failed) || length(items) == 0)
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

    .eachGroupTable = function(name, fun) {
      array <- private$.res()[[name]]
      for (g in private$.groupLevels()) {
        table <- tryCatch(array$get(key = g), error = function(e) NULL)
        if (!is.null(table))
          fun(table, g)
      }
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
      table$setNote("scheme", NULL)
      table$setNote("cond", NULL)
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
      p <- p + ggplot2::geom_hline(yintercept = 0, colour = "red", linetype = "dashed", linewidth = 0.6) +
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
      state <- holder$state
      need_se <- private$.dtfWanted()
      if (!is.null(state) && (!need_se || isTRUE(state$se)))
        return(state)
      anchors <- private$.dtfAnchors()
      main <- private$.res()$modelState$state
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
      holder$setState(value)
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
          res$DTFEffect$setNote("std", NULL)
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

    .dtf_plot = function(image, ggtheme, theme, ...) {
      if (length(private$.dtfAnchors()) == 0 || !private$.twoModel())
        return(FALSE)
      if (private$.nested())
        return(private$.drawMessage("Not available", private$.nestedEffectsText("The DTF plot", "is")))
      state <- private$.dtfModel()
      if (!identical(state$status, "ok"))
        return(FALSE)
      range <- private$.plotRange()
      plot <- private$.withFixedSeed(tryCatch(suppressWarnings(suppressMessages(
        private$.limited(mirt::DTF(state$model, plot = "sDTF", draws = private$.dtfDraws(), npts = 300,
                                   theta_lim = if (is.null(range)) c(-6, 6) else range)))), error = function(e) e))
      if (inherits(plot, "error") || !length(plot$panel.args))
        return(private$.drawMessage("Not available", if (inherits(plot, "error") && private$.timedOut(plot)) private$.timeoutText("The DTF plot")
                                                      else "The DTF plot could not be computed."))
      a <- plot$panel.args[[1]]
      common <- plot$panel.args.common
      private$.ggDraw(private$.gg_srf(a$x, a$y, common$lower, common$upper, "jamirtSDTF", NULL))
    },

    .fillAreaInfo = function(fitted_model) {
      table  <- private$.res()$AreaInfo
      bounds <- private$.areaBounds()
      if (!isTRUE(self$options$areainfo) || is.null(bounds) || private$.unipolar() || isTRUE(table$state$failed))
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
      cached <- holder$state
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
      holder$setState(value)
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
            private$.res()$ltState$setState(cmp)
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
      state <- res$modelState$state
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
        res$Coefs$setNote("equal", NULL)
        if (isTRUE(plan$second)) {
          inv2 <- if (!is.null(state$inv2)) state$inv2 else plan$inv2
          res$CoefsC$setNote("equal", NULL)
        }
        if (has3 && !is.null(state$inv3)) {
          flagged <- state$dif$flagged
          res$CoefsA$setNote("equal", NULL)
          res$CoefsA$setNote("same", NULL)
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
      res$dif_plot_img$setSize(max(450, 330 * nc), max(400, 300 * ceiling(n / nc) + 60))
    },

    .srmsr = function(m) {
      cols <- grep("^SRMSR", names(m), value = TRUE)
      if (length(cols) == 0)
        return(NA_real_)
      values <- suppressWarnings(as.numeric(unlist(m[cols])))
      if (all(is.na(values))) NA_real_ else mean(values, na.rm = TRUE)
    },


    .set1 = c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00", "#FFFF33", "#A65628", "#F781BF", "#999999"),
    .groupColors = function(n = length(private$.groupNames())) rep_len(private$.set1, n),

    .groupNames = function() {
      model <- private$.res()$modelState$state$model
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

    .groupTheme = function(plot) {
      if (!inherits(plot, "trellis"))
        return(plot)
      cols <- private$.groupColors()
      stats::update(plot, par.settings = list(superpose.line = list(col = cols),
                                              superpose.polygon = list(col = cols, border = cols),
                                              superpose.symbol = list(col = cols)))
    },

    .plotGroup = NULL,

    .curvePlotGroups = function(curves, ylab, main, facet, ylim = NULL, layout = NULL) {
      strip <- list(strip.background = list(col = "#9ECAE1"), strip.border = list(col = "black"))
      if (facet) {
        plot <- lattice::xyplot(y ~ Theta | item, curves, groups = curves$grp, type = "l", ylim = ylim,
                                xlab = expression(theta), ylab = ylab, main = main, as.table = TRUE,
                                layout = layout, par.strip.text = list(cex = 0.7), par.settings = strip,
                                auto.key = list(space = "right", points = FALSE, lines = TRUE))
        private$.groupTheme(plot)
      } else {
        lattice::xyplot(y ~ Theta | grp, curves, groups = curves$item, type = "l", ylim = ylim,
                        xlab = expression(theta), ylab = ylab, main = main, as.table = TRUE,
                        par.strip.text = list(cex = 0.7), par.settings = strip,
                        auto.key = list(space = "right", points = FALSE, lines = TRUE))
      }
    },

    .groupItemCurves = function(model, index, theta, curve) {
      gm <- private$.groupModels(model)
      names <- colnames(model@Data$data)
      do.call(rbind, lapply(names(gm), function(g) data.frame(
        y = unlist(lapply(index, function(i) curve(gm[[g]], i))),
        Theta = rep(theta, length(index)),
        item = factor(rep(names[index], each = length(theta)), levels = names[index]),
        grp = factor(g, levels = names(gm)),
        stringsAsFactors = FALSE)))
    },

    .scorePlot = function(model, index, range = c(-6, 6)) {
      theta <- seq(range[1], range[2], length.out = 200)
      Theta <- matrix(theta, ncol = 1)
      mins  <- model@Data$mins
      maxs  <- mirt::extract.mirt(model, "K") + mins - 1
      curves <- private$.groupItemCurves(model, index, theta, function(m, i)
        mirt::expected.item(mirt::extract.item(m, i), Theta, mins[i]))
      low  <- min(mins[index])
      high <- max(maxs[index])
      facet <- private$.facetItems()
      bump <- if (facet) (high - low) / 15 else 0.1
      private$.curvePlotGroups(curves, expression(S(theta)), "Expected Item Score", facet,
                               ylim = c(low - bump, high + bump), layout = if (facet) private$.facetLayout(length(index)))
    },

    .correctPlot = function(model, index, range = c(-6, 6)) {
      theta <- seq(range[1], range[2], length.out = 200)
      curves <- private$.groupItemCurves(model, index, theta, function(m, i)
        private$.correctProb(m, i, theta))
      facet <- private$.facetItems()
      private$.curvePlotGroups(curves, expression(P(theta)), "Item Characteristic Curves", facet,
                               ylim = c(-0.05, 1.05), layout = if (facet) private$.facetLayout(length(index)))
    },

    .correctTCC = function(model, range = c(-6, 6)) {
      theta <- seq(range[1], range[2], length.out = 200)
      gm <- private$.groupModels(model)
      n <- ncol(model@Data$data)
      curve <- do.call(rbind, lapply(names(gm), function(g) data.frame(
        y = rowSums(private$.correctProb(gm[[g]], seq_len(n), theta)), Theta = theta, grp = factor(g, levels = names(gm)))))
      private$.groupTheme(lattice::xyplot(y ~ Theta, curve, groups = curve$grp, type = "l", ylim = c(-0.05 * n, 1.05 * n),
                                          xlab = expression(theta), ylab = expression(T(theta)), main = "Expected Total Score",
                                          auto.key = list(space = "right", points = FALSE, lines = TRUE)))
    },

    .infoPlot = function(model, index, range = c(-6, 6)) {
      theta <- private$.thetaGrid(range, 200)
      Theta <- matrix(theta, ncol = 1)
      curves <- private$.groupItemCurves(model, index, theta, function(m, i)
        mirt::iteminfo(mirt::extract.item(m, i), Theta))
      facet <- private$.facetItems()
      private$.curvePlotGroups(curves, expression(I(theta)), "Item Information Trace Lines", facet,
                               layout = if (facet) private$.facetLayout(length(index)))
    },

    .groupVariance = function(gm) {
      v <- tryCatch(unname(mirt::coef(gm)$GroupPars[1, "COV_11"]), error = function(e) NA_real_)
      if (length(v) == 1 && is.finite(v) && v > 0) v else 1
    },

    .rxx_plot = function(image_rxx, ...) {
      if (private$.ggCurves()) return(private$.rxx_plotSingle(image_rxx, ...))
      model <- private$.plotModel()
      if (is.null(model)) return(FALSE)
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      theta <- private$.thetaGrid(range, 200)
      Theta <- matrix(theta, ncol = 1)
      gm <- private$.groupModels(model)
      curves <- do.call(rbind, lapply(names(gm), function(g) {
        info <- mirt::testinfo(gm[[g]], Theta)
        data.frame(y = info / (info + 1 / private$.groupVariance(gm[[g]])), Theta = theta, grp = factor(g, levels = names(gm)))
      }))
      plot <- lattice::xyplot(y ~ Theta, curves, groups = curves$grp, type = "l", ylim = c(-0.1, 1.1),
                              xlab = expression(theta), ylab = expression(r[xx](theta)), main = "Reliability",
                              auto.key = list(space = "right", points = FALSE, lines = TRUE))
      print(private$.shade(private$.groupTheme(plot)))
      TRUE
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
      if (private$.ggCurves()) return(private$.infoloss_plotSingle(image_infoloss, ...))
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)

      data <- private$.infoLossData(plotData)
      if (!is.null(data$error)) {
        private$.drawMessage("Error", data$error)
        return(TRUE)
      }
      groups <- colnames(data$loss)
      cols <- private$.groupColors(length(groups))
      graphics::matplot(data$theta, data$loss, type = "l", lty = 1, lwd = 1.5, col = cols,
                        xlab = expression(theta), ylab = "Information loss")
      private$.shadeBase()
      graphics::legend("bottomright", legend = groups, col = cols, lty = 1, lwd = 1.5, bty = "n", title = "Group")
      TRUE
    },

    .theta_plot = function(image_theta, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (private$.ggCurves()) return(private$.gg_thetaGroups(plotData))

      if (!is.null(private$.knownThetaVar())) {
        private$.drawMessage("Not available",
          "The latent trait is not estimated when fixed ability estimates are used.")
        return(TRUE)
      }
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      method <- private$.factorScoreMethod()

      theta <- if (!(private$.unipolar() && identical(method, "WML")))
        tryCatch(as.numeric(do.call(mirt::fscores,
                  list(plotData, method = if (identical(method, "WML")) "WLE" else method))),
                 error = function(e) NULL)
      group <- private$.personGroups(plotData)
      usable <- !is.null(theta) && length(theta) == length(group)
      if (usable)
        usable <- is.finite(theta) & private$.personAnswered(plotData)
      groups <- levels(group)
      cols <- private$.groupColors(length(groups))
      curves <- NULL
      if (!isFALSE(usable) && !is.null(theta)) {
        curves <- do.call(rbind, lapply(groups, function(g) {
          x <- theta[usable & group == g]
          if (length(x) < 2) return(NULL)
          d <- stats::density(x, from = range[1], to = range[2], n = 201)
          data.frame(x = d$x, y = d$y, grp = factor(g, levels = groups))
        }))
      }
      if (is.null(curves) || nrow(curves) == 0 || length(unique(curves$grp)) < length(groups)) {
        private$.drawMessage("Not available",
          sprintf("There are not enough finite estimates of the latent trait by the %s method in every group.", method))
        return(TRUE)
      }
      print(lattice::xyplot(y ~ x, curves, groups = curves$grp, type = "l",
                            xlab = expression(theta), ylab = "Density", xlim = range,
                            main = sprintf("Distribution of the %s Estimates of the Latent Trait", method),
                            par.settings = list(superpose.line = list(col = cols)),
                            auto.key = list(space = "right", points = FALSE, lines = TRUE)))
      TRUE
    },

    .test_fit_curve_plot = function(image_tfc, ...) {
      model <- private$.plotModel()
      if (is.null(model)) return(FALSE)
      if (private$.ggCurves()) return(private$.gg_testfitcurveGroups(model))
      if (!is.null(private$.knownThetaVar())) {
        private$.drawMessage("Not available", "The latent trait is not estimated when fixed ability estimates are used.")
        return(TRUE)
      }
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)

      n_items <- ncol(model@Data$data)
      theta <- private$.thetaGrid(range, 200)
      gm <- private$.groupModels(model)
      expected <- lapply(gm, function(m) tryCatch(
        if (private$.nested()) rowSums(private$.correctProb(m, seq_len(n_items), theta))
        else as.numeric(mirt::expected.test(m, matrix(theta, ncol = 1))),
        error = function(e) NULL))
      observed <- lapply(names(gm), function(g) {
        private$.gview <- g
        on.exit(private$.gview <- NULL)
        tryCatch(private$.observedTotals(gm[[g]]), error = function(e) NULL)
      })
      names(observed) <- names(gm)
      if (any(vapply(expected, is.null, TRUE))) {
        private$.drawMessage("Not available", "The expected total score could not be computed for the selected model and data.")
        return(TRUE)
      }
      if (any(vapply(observed, is.null, TRUE))) {
        private$.drawMessage("Not available",
                             sprintf(paste0("The observed total scores could not be computed: there are too few persons with an ",
                                            "estimate of the latent trait for %d bins in every group (each bin needs at least two persons)."),
                                     private$.bins()))
        return(TRUE)
      }
      groups <- names(gm)
      cols <- private$.groupColors(length(groups))
      lines <- do.call(rbind, lapply(groups, function(g) data.frame(x = theta, y = expected[[g]], grp = factor(g, levels = groups))))
      points <- do.call(rbind, lapply(groups, function(g) data.frame(x = observed[[g]]$theta, y = observed[[g]]$score, grp = factor(g, levels = groups))))
      floor_total <- observed[[1]]$floor[1]
      top_total <- observed[[1]]$top[1]
      span <- top_total - floor_total
      plot <- lattice::xyplot(y ~ x, lines, ylim = c(floor_total - 0.05 * span, top_total + 0.05 * span),
                     xlab = expression(theta), ylab = expression(T(theta)),
                     main = "Expected (Lines) and Observed (Points) Total Score",
                     panel = function(x, y, ...) {
                       for (k in seq_along(groups)) {
                         l <- lines[lines$grp == groups[k], ]
                         p <- points[points$grp == groups[k], ]
                         lattice::panel.lines(l$x, l$y, col = cols[k], lwd = 2)
                         lattice::panel.points(p$x, p$y, col = cols[k], pch = 16, cex = 1.2)
                       }
                     },
                     key = list(space = "bottom", columns = length(groups), text = list(groups),
                                lines = list(col = cols, lwd = 2), points = list(col = cols, pch = 16)))
      print(private$.shade(plot))
      TRUE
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
      if (private$.ggCurves()) return(private$.gg_abGroups(plotData))

      loc <- private$.itemLocations(plotData)
      loc <- if (!is.null(loc)) loc[is.finite(loc$a) & is.finite(loc$b), , drop = FALSE]
      if (is.null(loc) || nrow(loc) == 0) {
        private$.drawMessage("Not available", "The discriminations and the difficulties of the items could not be computed.")
        return(TRUE)
      }
      plot <- ggplot2::ggplot(loc, ggplot2::aes(x = b, y = a, label = item, colour = group)) +
        private$.shadeLayers("x") +
        ggplot2::geom_point() +
        ggrepel::geom_text_repel(max.overlaps = Inf, show.legend = FALSE) +
        ggplot2::scale_colour_brewer(palette = "Set1", name = "Group") +
        ggplot2::theme_classic() +
        ggplot2::labs(x = "b", y = "a")
      print(plot)
      TRUE
    },

    .wright_plot = function(image_wright, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (!private$.needPackages(c("ggplot2", "patchwork"))) return(TRUE)
      if (private$.ggCurves()) return(private$.gg_wrightGroups(plotData))
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      if (!is.null(private$.knownThetaVar())) {
        private$.drawMessage("Not available", "The latent trait is not estimated when fixed ability estimates are used.")
        return(TRUE)
      }

      loc <- private$.itemLocations(plotData)
      theta <- tryCatch(as.numeric(do.call(mirt::fscores, c(list(plotData), private$.densityArgs()))),
                        error = function(e) NULL)
      group <- private$.personGroups(plotData)
      ok <- !is.null(theta) && length(theta) == length(group)
      if (ok) {
        keep <- is.finite(theta) & private$.personAnswered(plotData)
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

      persons_plot <- ggplot2::ggplot(persons, ggplot2::aes(x = theta, fill = group, colour = group)) +
        do.call(ggplot2::geom_density, c(list(alpha = 0.4), private$.lineWidth(0.825))) +
        ggplot2::scale_fill_brewer(palette = "Set1", name = "Group") +
        ggplot2::scale_colour_brewer(palette = "Set1", name = "Group") +
        ggplot2::guides(fill = "none") +
        ggplot2::scale_x_continuous(limits = range, expand = c(0, 0)) +
        ggplot2::scale_y_reverse() +
        ggplot2::coord_flip() +
        ggplot2::theme_classic() +
        ggplot2::theme(axis.line.y = ggplot2::element_blank(), axis.text.y = ggplot2::element_blank(),
                       axis.ticks.y = ggplot2::element_blank(), axis.title.y = ggplot2::element_blank()) +
        ggplot2::labs(y = "Probability density")
      items_plot <- ggplot2::ggplot(loc, ggplot2::aes(x = item, y = b, colour = group)) +
        ggplot2::geom_point(position = ggplot2::position_dodge(width = 0.6)) +
        ggplot2::scale_colour_brewer(palette = "Set1", name = "Group") +
        ggplot2::scale_y_continuous(limits = range, expand = c(0, 0), position = "right") +
        ggplot2::theme_classic() +
        ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5)) +
        ggplot2::labs(x = "Item", y = "θ/b")
      map <- (persons_plot + items_plot + patchwork::plot_layout(widths = c(3, 5), guides = "collect")) &
        ggplot2::theme(plot.margin = ggplot2::margin(5.5, 0, 0, 5.5))
      suppressWarnings(print(map))
      TRUE
    },

    .envelopeModel = function() NULL,
    .groupTCC = function(range) {
      model <- private$.envelopeModelSingle()
      if (is.null(model) || length(private$.groupNames()) != 2)
        return(NULL)
      tryCatch(
        private$.withFixedSeed(
          private$.groupTheme(private$.limited(mirt::DTF(model, draws = 500, CI = private$.ciLevel() / 100, theta_lim = range, plot = "func", npts = 300))),
          seed = private$.seedValue()),
        error = function(e) NULL)
    },

    .tic_plot = function(image_tic, ...) {
      if (private$.ggCurves()) return(private$.tic_plotSingle(image_tic, ...))
      se_on <- isTRUE(self$options$tic_se)
      if (!se_on && !private$.nested())
        return(private$.tic_plotSingle(image_tic, ...))
      model <- private$.plotModel()
      if (is.null(model))
        return(FALSE)
      range <- private$.plotRange()
      if (is.null(range))
        return(TRUE)
      gm <- private$.groupModels(model)
      theta <- private$.thetaGrid(range, 301)
      Theta <- matrix(theta, ncol = 1)
      info <- lapply(gm, function(m) as.numeric(mirt::testinfo(m, Theta)))
      se <- lapply(info, function(i) ifelse(is.finite(i) & i > 0, 1 / sqrt(i), NA_real_))
      cols <- private$.groupColors(length(gm))
      top <- max(unlist(info), na.rm = TRUE)
      se_top <- if (se_on) max(unlist(se), na.rm = TRUE) else 1
      se_top <- min(se_top, max(5, 3 * stats::median(unlist(se), na.rm = TRUE)))
      op <- graphics::par(mar = c(4.5, 4.5, 3, if (se_on) 4.5 else 1))
      on.exit(graphics::par(op), add = TRUE)
      graphics::plot(NA, xlim = range(theta), ylim = c(0, top * (if (se_on) 1.05 else 1.12)), xlab = expression(theta), ylab = expression(I(theta)),
                     main = if (se_on) "Test Information and Standard Errors" else "Test Information", las = 1)
      private$.shadeBase()
      for (k in seq_along(gm))
        graphics::lines(theta, info[[k]], col = cols[k], lwd = 2)
      if (!se_on) {
        graphics::legend("top", legend = names(gm), col = cols, lty = 1, lwd = 2, bty = "n", horiz = TRUE, cex = 0.85)
        return(TRUE)
      }
      graphics::par(new = TRUE)
      graphics::plot(NA, xlim = range(theta), ylim = c(0, se_top * 1.05), axes = FALSE, xlab = "", ylab = "")
      for (k in seq_along(gm))
        graphics::lines(theta, se[[k]], col = cols[k], lwd = 2, lty = 2)
      graphics::axis(4, las = 1)
      graphics::mtext(expression(SE(theta)), side = 4, line = 3)
      graphics::legend("top", legend = c(names(gm), "Information", "Standard error"), col = c(cols, "black", "black"),
                       lty = c(rep(1, length(gm)), 1, 2), lwd = 2, bty = "n", horiz = FALSE, ncol = 2, cex = 0.85)
      TRUE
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
      if (private$.ggCurves()) return(private$.gg_modalGroups(plotData))
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)

      index <- private$.plotIndices()
      item_names <- colnames(plotData@Data$data)
      K <- as.numeric(mirt::extract.mirt(plotData, "K"))
      lowest <- as.numeric(plotData@Data$mins)
      index <- index[index <= length(item_names)]
      theta <- seq(range[1], range[2], length.out = 1001)
      gm <- private$.groupModels(plotData)
      groups <- names(gm)
      n_groups <- length(groups)
      problem <- NULL
      shelves <- lapply(index, function(i) tryCatch({
        found <- lapply(seq_along(gm), function(k) {
          s <- private$.modalShelves(gm[[k]], i, theta)
          if (nrow(s) == 0) NULL
          else data.frame(s, group = groups[k], offset = k, stringsAsFactors = FALSE)
        })
        found <- do.call(rbind, found)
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
      labels <- paste0("Item: ", item_names[index])
      shelves$panel <- factor(paste0("Item: ", shelves$item), levels = labels)
      shelves$group <- factor(shelves$group, levels = groups)
      band <- 0.8
      step <- band / n_groups
      shelves$y <- shelves$value - band / 2 + step * (shelves$offset - 0.5)
      blank <- data.frame(panel = factor(rep(labels, each = 2), levels = labels),
                          value = as.vector(rbind(lowest[index], lowest[index] + K[index] - 1)))

      thickness <- max(1, min(3, 22 * step / band / n_groups * 1.5))
      plot <- ggplot2::ggplot(shelves) +
        do.call(ggplot2::geom_segment,
                c(list(mapping = ggplot2::aes(x = xmin, xend = xmax, y = y, yend = y, colour = group),
                       lineend = "butt"), private$.lineWidth(thickness))) +
        ggplot2::geom_blank(data = blank, mapping = ggplot2::aes(y = value), inherit.aes = FALSE) +
        private$.shadeLayers("x") +
        ggplot2::scale_colour_brewer(palette = "Set1", name = "Group", drop = FALSE) +
        ggplot2::scale_y_continuous(breaks = function(limits) seq(ceiling(limits[1] - 1e-8), floor(limits[2] + 1e-8)),
                                    expand = c(0, 0.5)) +
        ggplot2::facet_wrap(~ panel, ncol = 1, scales = "free") +
        ggplot2::labs(x = expression(theta), y = "Most probable response category") +
        ggplot2::theme_minimal(base_size = 13) +
        ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                       panel.grid.minor.y = ggplot2::element_blank(),
                       strip.text = ggplot2::element_text(hjust = 0, face = "bold"),
                       legend.position = "bottom")
      print(plot)
      TRUE
    },

    .empiricalPanel = function(model, i, collapse, range) {
      gm <- private$.groupModels(model)
      lapply(names(gm), function(g) {
        panel <- do.call("itemfit", private$.itemfit_args(gm[[g]], i, collapse))
        if (inherits(panel, "trellis")) {
          title <- tryCatch(as.character(panel$main), error = function(e) character())
          panel <- stats::update(panel, xlim = range,
                                 main = if (length(title) == 1) paste0(title, " (", g, ")") else paste0("Group ", g))
          panel <- private$.shade(panel)
        }
        panel
      })
    },

    .printPanels = function(panels) {
      total <- length(panels)
      for (k in seq_len(total))
        if (inherits(panels[[k]], "trellis"))
          print(panels[[k]], split = c(1, k, 1, total), more = k < total)
    },

    .itemfit_plot = function(image_itemfit, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (private$.ggCurves()) return(private$.gg_fitGroups(plotData, "item"))

      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      index <- if (private$.fitItemsChosen()) private$.fitIndices() else 1L
      panels <- list()
      for (i in index)
        panels <- c(panels, private$.empiricalPanel(plotData, i, TRUE, range))
      private$.printPanels(panels)
      TRUE
    },

    .catfit_plot = function(image_catfit, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (private$.ggCurves()) return(private$.gg_fitGroups(plotData, "category"))
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)

      index <- if (private$.fitItemsChosen()) private$.fitIndices() else 1L
      problem <- NULL
      panels <- list()
      for (i in index)
        panels <- c(panels, tryCatch(private$.empiricalPanel(plotData, i, FALSE, range),
                                     error = function(e) { problem <<- conditionMessage(e); list() }))
      if (!any(vapply(panels, inherits, TRUE, what = "trellis"))) {
        private$.drawMessage("Not available",
                             paste0("The category fit plot could not be drawn for the selected model and items.",
                                    if (!is.null(problem)) paste0(" mirt said: ", trimws(gsub("[[:space:]]+", " ", problem))) else ""))
        return(TRUE)
      }
      private$.printPanels(panels)
      TRUE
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
        ggrepel::geom_text_repel(max.overlaps = Inf, size = 16 / ggplot2::.pt, show.legend = FALSE) +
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

    .cutoffText = function(cutoff) {
      text <- format(round(cutoff, 4))
      if (length(cutoff) > 1 && !is.null(names(cutoff)))
        paste(paste0(names(cutoff), ": ", text), collapse = ", ")
      else
        paste(text, collapse = ", ")
    },



    .coefsDone = FALSE,
    .modelRefitted = FALSE,

    .fitLabels = c(G2 = "G²", M2 = "M₂", M2star = "M₂*", C2 = "C₂"),

    .itemFitRows = list(
      X2      = "X2",
      G2      = "G2",
      S_X2    = "S_X2",
      Zh      = "Zh",
      PV_Q1   = "PV_Q1",
      infit   = c("infit", "outfit"),
      z_infit = c("z_infit", "z_outfit")
    ),
    .itemFitMirtStat = c(
      X2 = "X2", G2 = "G2", S_X2 = "S_X2", Zh = "Zh", PV_Q1 = "PV_Q1",
      infit = "infit", outfit = "infit", z_infit = "infit", z_outfit = "infit"
    ),
    .itemFitLabels = c(
      X2 = "χ²", G2 = "G²", S_X2 = "S-χ²",
      Zh = "z<sub>h</sub>",
      PV_Q1 = "PV-Q<sub>1</sub>",
      infit = "Infit", outfit = "Outfit",
      z_infit = "z<sub>Infit</sub>", z_outfit = "z<sub>Outfit</sub>"
    ),
    .itemFitColumns = list(
      X2       = list(value = "X2",    df = "df.X2",    p = "p.X2",    rmsea = "RMSEA.X2"),
      G2       = list(value = "G2",    df = "df.G2",    p = "p.G2",    rmsea = "RMSEA.G2"),
      S_X2     = list(value = "S_X2",  df = "df.S_X2",  p = "p.S_X2",  rmsea = "RMSEA.S_X2"),
      PV_Q1    = list(value = "PV_Q1", df = "df.PV_Q1", p = "p.PV_Q1", rmsea = "RMSEA.PV_Q1"),
      Zh       = list(value = "Zh"),
      infit    = list(value = "infit"),
      outfit   = list(value = "outfit"),
      z_infit  = list(value = "z.infit"),
      z_outfit = list(value = "z.outfit")
    ),
    .latentLabels = c(mean = "\u03bc<sub>\u03b8</sub>",
                      var  = "\u03c3<sup>2</sup><sub>\u03b8</sub>"),
    .pfCache = list(),
    .imageNames = c("ccc_plot", "icc_plot", "iic_plot", "tcc_plot", "tic_plot",
                    "rxx_plot", "infoloss_plot", "theta_plot", "itemfit_plot",
                    "testfit_plot", "prf_plot", "ab_plot", "wright_plot", "guttman_plot",
                    "distractor_plot", "guess_plot", "test_fit_curve_plot", "catfit_plot", "modal_plot",
                    "dif_plot_img", "dtf_plot_img"),


    .resIndex = NULL,

    .res = function() {
      if (is.null(private$.resIndex)) {
        index <- new.env(parent = emptyenv())
        walk <- function(group) {
          for (child in group$items) {
            assign(child$name, child, envir = index)
            if (inherits(child, "Group"))
              walk(child)
          }
        }
        walk(self$results)
        private$.resIndex <- index
      }
      private$.resIndex
    },


    .init = function() {
      private$.addGroupTables()
      private$.refreshDisplay()
      private$.sizeImages()
      if (private$.itemsReady())
        private$.declareRows()
    },

    .dedupTitles = function() {
      vis <- function(el) isTRUE(tryCatch(el$visible, error = function(e) FALSE))
      walk <- function(group) for (child in group$items) if (inherits(child, "Group")) {
        kids <- Filter(vis, child$items)
        if (length(kids) == 1L && inherits(kids[[1]], "Image")) kids[[1]]$setTitle("")
        walk(child)
      }
      try(walk(self$results), silent = TRUE)
    },

    .postInit = function() {
      on.exit(private$.dedupTitles(), add = TRUE)
      private$.dropStaleModel()
      private$.refreshDisplay()
      private$.refreshItemFitLabels()
      try(private$.dropCIRowsIfModelFailed(), silent = TRUE)
      try(private$.fillCoefsFromCache(), silent = TRUE)
      try(private$.fillCoefsExtraFromCache(), silent = TRUE)
      try(private$.fillLoadingsFromCache(), silent = TRUE)
      try(private$.fillItemFit(NULL, compute = FALSE), silent = TRUE)
      try(private$.syncOutputs(), silent = TRUE)
    },

    .run = function() {
      on.exit(private$.dedupTitles(), add = TRUE)

      if (!is.null(private$.groupSelectProblem()))
        jmvcore::reject(private$.groupSelectProblem())
      if (!private$.itemsReady())
        return()

      private$.examineeResolve()
      private$.dropStaleModel()
      fit <- private$.getModel()
      private$.refreshDisplay()

      if (!identical(fit$status, "ok")) {
        try(private$.dropCIRowsIfModelFailed(), silent = TRUE)
        private$.dropPendingOutputs()
        return()
      }

      fitted_model <- fit$model

      private$.difFill(fit)
      private$.fillDsf()
      private$.fillEffects(fit)
      private$.fillRmsd()
      private$.fillDTF()
      private$.fillLatentTest()
      private$.fillCoefs(fitted_model, compute = TRUE)
      private$.fillCoefsExtra(fit, compute = TRUE)
      private$.fillLoadings(fitted_model)
      private$.fillAreaInfo(fitted_model)
      if (!private$.parsCalibrated()) {
        private$.fillWaldTest(fitted_model)
        try(private$.fillThrEqui(fitted_model), silent = TRUE)
        private$.fillLatentPars(fitted_model)
        private$.fillModelFit(fitted_model)
        private$.fillRelativeFit(fitted_model)
        private$.fillItemFit(fitted_model)
        private$.fillLocalDependence(fitted_model)
        private$.fillModelComparison(fitted_model)
        private$.fillNonNested(fitted_model)
        private$.fillDistractor(fitted_model)
        private$.fillGuess(fitted_model)
      }
      tryCatch(private$.fillBorderline(fitted_model), error = function(e) {
        t <- private$.res()$Borderline
        if (!is.null(t) && isTRUE(t$visible) && t$rowCount == 0)
          t$setError(paste0("The borderline examinees could not be computed (", sub("[[:space:]]+$", "", conditionMessage(e)), ")."))
      })
      try(private$.pfitPrepare(fitted_model), silent = TRUE)
      private$.saveVariables(fitted_model)
      private$.dropPendingOutputs()

      private$.refreshDisplay()
      if (private$.ggCurves() && (isTRUE(self$options$facet_cats) || private$.ggGroupCount() > 1L) && !is.null(private$.res()$ccc_plot))
        try(private$.sizeImages(), silent = TRUE)
      private$.markImages()
    },


    .itemsReady = function() {
      items <- self$options$items
      !is.null(items) && length(items) >= 2 && private$.groupsReady()
    },

    .asChr = function(x) as.character(unlist(x)),


    .type = function() {
      variant <- private$.variant()
      if (!is.na(variant))
        return(variant)
      type <- as.character(self$options$itemtype)
      if (identical(type, "3PL") && identical(as.character(self$options$asymptote), "upper"))
        type <- "3PLu"
      if (private$.nested())
        type <- unname(private$.nestedTypes[type])
      type
    },

    .nestedTypes = c(`2PL` = "2PLNRM", `3PL` = "3PLNRM", `3PLu` = "3PLuNRM", `4PL` = "4PLNRM"),

    .nested = function() {
      isTRUE(self$options$use_nested) &&
        as.character(self$options$itemtype) %in% c("2PL", "3PL", "4PL")
    },


    .variant = function() {
      opts <- self$options
      type <- as.character(opts$itemtype)
      if (identical(type, "graded") && isTRUE(opts$restrict_grsm))
        "grsm"
      else if (identical(type, "gpcmIRT") && isTRUE(opts$restrict_rsm))
        "rsm"
      else if (identical(type, "gpcmIRT") && isTRUE(opts$restrict_pcm))
        "pcm"
      else if (identical(type, "ggum") && isTRUE(opts$restrict_gum))
        "gum"
      else if (identical(type, "ghcm") && isTRUE(opts$restrict_hcm))
        "hcm"
      else
        NA_character_
    },

    .sharedVariants = c("grsm", "rsm", "gum"),

    .mirtTypeOf = function(type) {
      switch(type, pcm = "Rasch", gum = "ggum", type)
    },

    .mirtModel = function(variant = private$.variant()) {
      if (!is.na(variant) && identical(variant, "gum")) private$.gumModel() else 1
    },

    .categoryCounts = function() {
      data <- tryCatch(private$.modelData(), error = function(e) NULL)
      if (is.null(data) || !is.matrix(data) || nrow(data) == 0)
        return(NULL)
      apply(data, 2, function(x) {
        x <- x[!is.na(x)]
        if (length(x) == 0) NA_integer_ else as.integer(round(max(x) - min(x))) + 1L
      })
    },

    .gumModel = function() {
      counts <- private$.categoryCounts()
      J <- length(counts)
      K <- suppressWarnings(max(counts, na.rm = TRUE))
      if (J < 2 || !is.finite(K) || K < 2)
        return(1)
      paste0("F = 1-", J, "\n",
             "START = (1-", J, ", a1, 1)\n",
             "FIXED = (1-", J, ", a1)\n",
             "CONSTRAIN = ", paste0("(1-", J, ", t", seq_len(K - 1), ")", collapse = ", "),
             "\nCOV = F*F")
    },

    .variantProblem = function(variant = private$.variant()) {
      if (is.na(variant) || !variant %in% private$.sharedVariants)
        return(NULL)
      counts <- private$.categoryCounts()
      if (is.null(counts) || any(is.na(counts)) || length(unique(counts)) != 1)
        return(sprintf(paste0("The %s needs all the items to have the same number of response categories ",
                              "(its parameters are shared by the items)."),
                       private$.modelNames[[variant]]))
      if (counts[1] < 3)
        return(sprintf("The %s needs items with at least three response categories.", private$.modelNames[[variant]]))
      NULL
    },

    .fitKey = function() {
      paste(private$.mirtType(), if (is.na(private$.variant())) "-" else private$.variant(),
            if (private$.parsUsed()) paste0(if (private$.parsCalibrated()) "calibrated:" else "", private$.parsTableName()) else "-",
            sep = "/")
    },

    .unipolar = function() identical(as.character(self$options$itemtype), "ULL"),

    .unipolarFloor = 0.02,
    .unipolarCeiling = 36,

    .densityOption = function() {
      if (private$.unipolar() || private$.parsCalibrated()) "Gaussian" else as.character(self$options$dentype)
    },

    .areaBounds = function() {
      lower <- suppressWarnings(as.numeric(self$options$areainfo_l))
      upper <- suppressWarnings(as.numeric(self$options$areainfo_u))
      if (length(lower) != 1 || length(upper) != 1 || is.na(lower) || is.na(upper))
        return(NULL)
      c(lower, upper)
    },

    .needsValue = function(table, rowKey, col) {
      table$getCell(rowKey = rowKey, col = col)$isNotFilled()
    },

    .chosenIndices = function(chosen) {
      which(private$.asChr(self$options$items) %in% private$.asChr(chosen))
    },

    .plotIndices = function() {
      index <- private$.chosenIndices(self$options$plot_items)
      if (length(index) == 0 && !isTRUE(self$options$plot_items_set)) 1L else index
    },

    .facetItems = function() {
      isTRUE(self$options$facet_items) && length(private$.plotIndices()) > 1
    },

    .fitIndices = function() {
      index <- private$.chosenIndices(self$options$fit_items)
      if (length(index) == 0) seq_along(private$.asChr(self$options$items)) else index
    },

    .fitItemsChosen = function() {
      length(private$.chosenIndices(self$options$fit_items)) > 0
    },

    .fitItemNames = function() private$.asChr(self$options$items)[private$.fitIndices()],

    .itemFitDisplayStats = function() {
      selected <- private$.asChr(self$options$itemfit)
      as.character(unlist(private$.itemFitRows[selected], use.names = FALSE))
    },

    .itemFitRowKey = function(item, stat) paste0(stat, "|", item),

    .itemFitFailed = function() {
      failed <- private$.res()$ItemFit$state$failed
      if (is.character(failed))
        return(failed)
      if (isTRUE(failed))
        return(unique(unname(private$.itemFitMirtStat[private$.itemFitDisplayStats()])))
      character()
    },

    .nestedNoFit = c("S_X2", "infit"),

    .itemFitFailedNote = function(shown, failed) {
      lost <- shown[unname(private$.itemFitMirtStat[shown]) %in% failed]
      results <- tryCatch(private$.res()$ItemFit$state$results, error = function(e) NULL)
      partial <- character()
      if (is.list(results))
        for (stat in setdiff(shown, lost)) {
          missing <- attr(results[[unname(private$.itemFitMirtStat[stat])]], "missing_items")
          if (length(missing) > 0)
            partial <- c(partial, sprintf("%s could not be computed for %s.", unname(private$.itemFitLabels[stat]),
                                          paste(missing, collapse = ", ")))
        }
      partial <- if (length(partial) > 0) paste(partial, collapse = " ")
      if (length(lost) == 0)
        return(partial)
      sums <- if (private$.nested())
        lost[unname(private$.itemFitMirtStat[lost]) %in% private$.nestedNoFit] else character()
      lost <- setdiff(lost, sums)
      paste(c(
        partial,
        if (length(sums) > 0)
          sprintf(paste0("%s %s not available for nested logistic models: they are based on sums of the ",
                         "response codes, which have no meaning for the options of a multiple-choice item."),
                  paste(unname(private$.itemFitLabels[sums]), collapse = ", "),
                  if (length(sums) == 1) "is" else "are"),
        if (length(lost) > 0)
          sprintf("%s could not be computed for the selected model and items.",
                  paste(unname(private$.itemFitLabels[lost]), collapse = ", "))),
        collapse = " ")
    },


    .refreshDisplay = function() {
      res   <- private$.res()
      opts  <- self$options
      ready <- private$.itemsReady()
      type  <- private$.type()

      fit_state <- res$modelState$state
      model_ok  <- is.null(fit_state) || identical(fit_state$status, "ok")
      usable    <- ready && model_ok
      calibrated <- private$.parsCalibrated()
      testable   <- usable && !calibrated

      comp_state <- res$comparisonState$state
      comp_ok    <- is.null(comp_state) || identical(comp_state$status, "ok")

      nominal <- identical(type, "nominal")
      shown_type <- if (is.na(private$.variant())) (if (identical(type, "Rasch")) "1PL" else type) else private$.modelNames[[type]]

      res$Coefs$setVisible(ready)
      res$Coefs$setTitle(private$.paramsTitle())

      res$Loadings$setVisible(
        usable && isTRUE(opts$std_loadings) && !private$.unipolar() &&
          !isTRUE(res$Loadings$state$failed))

      res$ModelFit$setVisible(
        testable && length(private$.asChr(opts$fit)) > 0)

      shown      <- private$.itemFitDisplayStats()
      private$.eachGroup(function(g, gm) {
        failed_fit <- private$.itemFitFailed()
        res$ItemFit$setVisible(
          testable && length(shown) > 0 &&
            !all(unname(private$.itemFitMirtStat[shown]) %in% failed_fit))
        res$ItemFit$setNote("failed", private$.itemFitFailedNote(shown, failed_fit))
      })
      res$ItemFit$setVisible(testable && length(shown) > 0)

      res$LatentPars$setVisible(usable && private$.latentWanted())

      res$AreaInfo$setVisible(
        usable && isTRUE(opts$areainfo) && !private$.unipolar() &&
          !is.null(private$.areaBounds()) && !isTRUE(res$AreaInfo$state$failed))

      res$RelativeFit$setVisible(
        testable && length(private$.relFitSelected()) > 0 && is.null(private$.knownThetaVar()))

      alt_chosen <- !identical(as.character(opts$altitemtype), "none")
      res$ModelComparison$setVisible(
        testable && alt_chosen && (!private$.altNested() || comp_ok))
      res$ModelComparison$setNote("invalid", if (testable && alt_chosen) private$.altProblem())
      res$ModelComparison$setNote("delta", NULL)

      nn_state   <- res$nonNestedState$state
      nn_chosen  <- !is.na(private$.nnBase())
      nn_problem <- if (testable && nn_chosen) {
        static <- private$.nnProblem()
        if (is.null(static)) nn_state$problem else static
      }
      wald_on <- usable && private$.parsTest()
      res$WaldTest$setVisible(wald_on)
      res$WaldTest$setNote("problem", if (wald_on) res$WaldTest$state$problem)
      res$WaldTest$setNote("wald", if (wald_on && is.null(res$WaldTest$state$problem)) res$WaldTest$state$note)

      res$NonNestedComparison$setVisible(testable && nn_chosen)
      res$NonNestedComparison$setNote("problem", nn_problem)
      res$NonNestedComparison$setNote("order", NULL)
      res$NonNestedComparison$setNote("effect", NULL)

      private$.eachGroup(function(g, gm) {
        for (test in private$.ldTests) {
          table <- res[[test$table]]
          table$setVisible(testable && isTRUE(opts[[test$option]]))
          table$setNote("matrix", private$.ldTestNote())
          table$setNote("failed", table$state$failed)
        }
        res$LDCorr$setVisible(testable && private$.ldAny() && !isTRUE(res$LDCorr$state$failed))
        res$LDCorr$setTitle(paste(private$.ldCorrLabel(), "residual correlations for group", g))
        res$LDCorr$setNote("matrix", private$.ldCorrNote(
          if (!is.null(res$LDCorr$state$source)) res$LDCorr$state$source else private$.ldCorrSource()))
        res$LDCorr$setNote("q3", res$LDCorr$state$q3)
        res$LDCorr$setNote("failed", res$LDCorr$state$failed)
      })
      for (test in private$.ldTests)
        res[[test$table]]$setVisible(testable && isTRUE(opts[[test$option]]))
      res$LDCorr$setVisible(testable && private$.ldAny())
      private$.difDisplay(ready, model_ok)

      some <- usable && length(private$.plotIndices()) > 0
      res$icc_plot$setVisible(some && !nominal && isTRUE(opts$icc))
      res$ccc_plot$setVisible(some && private$.polytomousType() && isTRUE(opts$ccc))
      if (!is.null(res$occ_plot)) {
        res$occ_plot$setVisible(some && type %in% private$.occTypes && isTRUE(opts$occ))
        res$scc_plot$setVisible(some && type %in% private$.sccTypes && isTRUE(opts$scc))
        res$pid_plot$setVisible(some && type %in% private$.pidTypes && isTRUE(opts$pid))
      }
      res$prf_plot$setVisible(
        usable && type %in% c("Rasch", "2PL", "3PL") && private$.prfWanted())
      res$Coefs$setNote("prf", NULL)
      pf_used <- list(
        person_fit = isTRUE(opts$person_fit) && !is.null(private$.pfStat("fit")) && !is.null(private$.pfFunction(private$.pfStat("fit"))),
        aberrant_flag = isTRUE(opts$aberrant_flag) && !is.null(private$.pfStat("flag")) && !is.null(private$.pfFunction(private$.pfStat("flag"))),
        prf_plot = usable && type %in% c("Rasch", "2PL", "3PL") && private$.prfWanted())
      for (name in names(pf_used))
        if (is.function(res[[name]]$setRefs))
          res[[name]]$setRefs(if (isTRUE(pf_used[[name]])) "PerFit" else character())
      res$ab_plot$setVisible(usable && isTRUE(opts$ab_scatter) && private$.abSupported())
      res$wright_plot$setVisible(testable && isTRUE(opts$wright_map) && private$.locSupported())
      res$guttman_plot$setVisible(usable && isTRUE(opts$guttman) && private$.locSupported())
      res$modal_plot$setVisible(some && isTRUE(opts$modal_plot) && private$.polytomousType())
      res$distractor_plot$setVisible(usable && private$.distractorWanted())
      res$guess_plot$setVisible(usable && private$.guessWanted())
      res$test_fit_curve_plot$setVisible(testable && !nominal && isTRUE(opts$test_fit_curve))
      res$catfit_plot$setVisible(testable && isTRUE(opts$cat_fit_plot) && private$.catFitSupported())
      res$tcc_plot$setVisible(usable && !nominal && isTRUE(opts$tcc))
      res$iic_plot$setVisible(some && isTRUE(opts$iic))
      res$tic_plot$setVisible(usable && !nominal && isTRUE(opts$tic))
      res$rxx_plot$setVisible(usable && !nominal && isTRUE(opts$rxx))
      res$infoloss_plot$setVisible(usable && isTRUE(opts$info_loss))
      res$theta_plot$setVisible(testable && !nominal && isTRUE(opts$theta_dist))
      res$itemfit_plot$setVisible(testable && isTRUE(opts$item_fit_plot))
      res$testfit_plot$setVisible(testable && !nominal && !private$.nested() && isTRUE(opts$test_fit_plot))

      msg <- NULL
      if (ready && !model_ok) {
        if (identical(fit_state$status, "invalid")) {
          msg <- fit_state$message
        } else if (identical(fit_state$status, "noconv")) {
          msg <- paste0(sprintf(paste0("The %s model did not converge within %s iterations. ",
                                       "Increase the maximum number of iterations, raise the convergence tolerance or ",
                                       "choose a simpler model."),
                                shown_type, opts$iter),
                        private$.noconvHint())
        } else {
          msg <- paste0(sprintf("The %s model could not be estimated for the selected items.", shown_type),
                        if (is.character(fit_state$why)) fit_state$why else "")
        }
      }
      res$Coefs$setNote("fit", msg)

      ci_msg <- NULL
      if (ready && model_ok && private$.limitsAsked()) {
        se_state <- res$seModelState$state
        what <- private$.limitsWhat()
        if (private$.parsCalibrated()) {
          ci_msg <- paste0("The item parameters are the calibrated values that were entered, so they ",
                           "have no ", what, ".")
        } else if (isTRUE(fit_state$fixed$all) && private$.parsUsed()) {
          ci_msg <- paste0("All item parameters are fixed at pre-calibrated values, so they ",
                           "have no ", what, ".")
        } else if (private$.ciImpossible()) {
          ci_msg <- if (identical(private$.densityOption(), "Davidian"))
            paste0(private$.capitalize(what), " are not available for a Davidian curve ",
                   "latent distribution density.")
          else
            paste0(private$.capitalize(what), " are not available when fixed ability ",
                   "estimates are used.")
        } else if (private$.ciAsked() && is.null(private$.ciLevel())) {
          ci_msg <- "The confidence level must be greater than 0 and less than 100."
        } else if (!is.null(se_state) && !identical(se_state$status, "ok")) {
          ci_msg <- paste0(private$.capitalize(what), " could not be computed for the selected ",
                           "model, data, estimation algorithm or standard error type. ",
                           "Try another standard error type.")
        }
      }
      res$Coefs$setNote("ci", ci_msg)
      res$CoefsC$setNote("ci", ci_msg)
      res$CoefsA$setNote("ci", ci_msg)

      fixed_msg <- NULL
      if (ready && model_ok && !is.null(fit_state$fixed) && private$.parsUsed())
        fixed_msg <- paste(fit_state$fixed$notes, collapse = " ")
      res$Coefs$setNote("fixed", fixed_msg)

      known_msg <- NULL
      if (ready && model_ok && !is.null(private$.knownThetaVar())) {
        n_known <- fit_state$known$n
        known_msg <- sprintf(paste0("The item parameters were estimated for the fixed ability estimates ",
                                    "in %s%s. The latent trait is not estimated, so G\u00b2, the relative fit ",
                                    "indices, the model comparisons and the latent trait distribution plot are not available."),
                             private$.knownThetaVar(),
                             if (is.numeric(n_known)) sprintf(" (%d persons)", as.integer(n_known)) else "")
      }
      res$Coefs$setNote("known", known_msg)
      if (!private$.limitsAsked())
        res$Coefs$setNote("ci_fixed", NULL)

      private$.syncGroups()
    },

    .syncGroups = function() {
      sync <- function(group, root = FALSE) {
        any_visible <- FALSE
        for (child in group$items) {
          shown <- if (inherits(child, "Group")) sync(child) else isTRUE(child$visible)
          any_visible <- any_visible || shown
        }
        if (!root)
          group$setVisible(any_visible)
        any_visible
      }
      sync(self$results, root = TRUE)
      invisible(NULL)
    },

    .paramsTitle = function() {
      type <- tryCatch(private$.type(), error = function(e) NA_character_)
      name <- unname(private$.modelTitles[type])
      if (length(name) != 1 || is.na(name))
        return("Item Parameters")
      paste(name, "Parameters")
    },

    .ldCorrTitle = function() {
      kind <- as.character(self$options$ld_corr)
      label <- if (identical(kind, "q3")) "Q\u2083" else "Signed Cram\u00e9r's V"
      paste(label, "Residual Correlations")
    },

    .markImages = function() {
      for (name in private$.imageNames) {
        image <- private$.res()[[name]]
        image$setState(if (isTRUE(image$visible)) TRUE else NULL)
      }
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

    .itemFitLabelValues = function(item, k, stat) {
      list(item = if (k == 1) item else "",
           statistic = unname(private$.itemFitLabels[stat]))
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


    .modelData = function() {
      data <- private$.rawData()
      if (private$.binaryScoring()) {
        scored <- private$.scoredData()
        if (!is.null(scored))
          return(scored)
      }
      data
    },

    .rawData = function() {
      items <- private$.asChr(self$options$items)
      codes <- sapply(self$data[, items, drop = FALSE], private$.responseCodes)
      private$.blankMissingGroup(matrix(codes, nrow = nrow(self$data), ncol = length(items), dimnames = list(NULL, items)))
    },

    .keyDichotomous = c("Rasch", "2PL", "3PL", "4PL", "5PL", "ideal"),

    .binaryScoring = function() {
      if (private$.nested() || !(as.character(self$options$itemtype) %in% private$.keyDichotomous))
        return(FALSE)
      read <- private$.keyValues()
      any(!is.na(read$values)) || length(read$bad) > 0
    },

    .keyed = function() private$.nested() || private$.binaryScoring(),

    .responseCodes = function(x) {
      text <- private$.responseText(x)
      if (private$.isLetters(text) && private$.keyed())
        return(as.numeric(match(toupper(text), LETTERS)))
      as.numeric(text)
    },

    .missingCodes = function() {
      s <- NULL
      if (is.null(s) || length(s) != 1L || is.na(s))
        return(character())
      parts <- trimws(unlist(strsplit(as.character(s), "[,;]")))
      parts <- unlist(lapply(parts, function(p) {
        w <- strsplit(p, "[[:space:]]+")[[1]]
        if (length(w) > 1L && all(!is.na(suppressWarnings(as.numeric(w))))) w else p
      }), use.names = FALSE)
      parts[nzchar(parts)]
    },

    .responseText = function(x) {
      text <- trimws(as.character(x))
      text[!is.na(text) & !nzchar(text)] <- NA_character_
      codes <- private$.missingCodes()
      if (length(codes) > 0L) {
        hit <- !is.na(text) & tolower(text) %in% tolower(codes)
        numbers <- suppressWarnings(as.numeric(codes))
        numbers <- numbers[is.finite(numbers)]
        if (length(numbers) > 0L)
          hit <- hit | (!is.na(text) & suppressWarnings(as.numeric(text)) %in% numbers)
        text[hit] <- NA_character_
      }
      text
    },

    .isLetters = function(text) {
      present <- text[!is.na(text)]
      length(present) > 0 && all(grepl("^[A-Za-z]$", present))
    },

    .lettersInData = function() {
      if (!private$.keyed())
        return(FALSE)
      any(vapply(self$data[, self$options$items], function(x) private$.isLetters(private$.responseText(x)), TRUE))
    },

    .dentype = function() {
      dentype <- private$.densityOption()
      if (identical(dentype, "Davidian"))
        dentype <- paste0("Davidian-", as.integer(self$options$davidian))
      dentype
    },

    .densityArgs = function() {
      if (identical(private$.densityOption(), "Gaussian")) list()
      else list(use_dentype_estimate = TRUE)
    },


    .knownThetaVar = function() {
      if (!isTRUE(self$options$use_theta))
        return(NULL)
      var <- self$options$known_theta
      if (is.null(var) || length(var) != 1 || is.na(var) || !nzchar(var))
        return(NULL)
      as.character(var)
    },

    .knownTheta = function() {
      var <- private$.knownThetaVar()
      if (is.null(var))
        return(NULL)
      if (var %in% private$.asChr(self$options$items))
        return(list(problem = "The variable with the fixed ability estimates cannot also be one of the items."))
      x <- self$data[[var]]
      values <- if (is.null(x)) NULL else suppressWarnings(as.numeric(as.character(x)))
      if (is.null(values) || length(values) != nrow(self$data) || sum(is.finite(values)) < 2 ||
          stats::var(values[is.finite(values)]) <= 0)
        return(list(problem = paste0("The fixed ability estimates must be numbers ",
                                     "(at least two different values).")))
      values[!is.finite(values)] <- NA_real_
      if (private$.unipolar() && any(values <= 0, na.rm = TRUE))
        return(list(problem = paste0("The fixed ability estimates must be greater than 0 for the ",
                                     "unipolar log-logistic model, whose latent trait is positive.")))
      list(values = values)
    },

    .technical = function() {
      out <- list(NCYCLES = self$options$iter)
      maxquad <- suppressWarnings(as.integer(self$options$maxquad))
      if (length(maxquad) == 1L && !is.na(maxquad) && maxquad >= 100L && maxquad != 20000L)
        out$MAXQUAD <- maxquad
      out
    },

    .optimArgs = function() {
      out <- list()
      if (identical(as.character(self$options$optimizer), "NR") && !identical(as.character(self$options$estimator), "MHRM"))
        out$optimizer <- "NR"
      if (identical(as.character(self$options$accelerate), "squarem"))
        out$accelerate <- "squarem"
      out
    },

    .noconvHint = function() "",

    .tolArgs = function() {
      tol <- suppressWarnings(as.numeric(self$options$tol))
      if (length(tol) != 1 || !is.finite(tol) || tol <= 0 || isTRUE(all.equal(tol, 1e-4)))
        return(list())
      list(TOL = tol)
    },

    .knownThetaPars = function(theta, sv = NULL) {
      opts <- self$options
      type <- private$.mirtType()
      data <- private$.modelData()
      args <- c(list(data, model = private$.mirtModel(), itemtype = type, method = opts$estimator,
                     dentype = private$.dentype(), technical = private$.technical()),
                private$.mirtKey())
      if (is.null(sv))
        sv <- tryCatch(suppressWarnings(suppressMessages(do.call(mirt::mirt, c(args, list(pars = "values"))))),
                       error = function(e) NULL)
      if (is.null(sv))
        return(NULL)
      start <- tryCatch(suppressWarnings(suppressMessages(
        do.call(mirt::mirt, c(args, list(pars = sv, TOL = NaN, verbose = FALSE))))),
        error = function(e) NULL)
      if (is.null(start))
        return(NULL)

      known <- is.finite(theta)
      maxit <- max(1000L, as.integer(opts$iter) * 2L)
      converged <- TRUE
      for (i in seq_len(ncol(data))) {
        item <- start@ParObjects$pars[[i]]
        free <- which(item@est)
        if (length(free) == 0)
          next
        x    <- data[, i]
        use  <- known & !is.na(x)
        cats <- sort(unique(x[!is.na(x)]))
        y    <- match(x[use], cats)
        if (length(y) == 0)
          return(NULL)
        abilities <- matrix(theta[use], ncol = 1)
        cells <- cbind(seq_along(y), y)
        nll <- function(p) {
          item@par[free] <- p
          probs <- mirt::probtrace(item, abilities)
          -sum(log(pmax(probs[cells], 1e-300)))
        }
        lower <- item@lbound[free]
        upper <- item@ubound[free]
        names_free <- names(item@est)[free]
        starts <- list(item@par[free])
        slopes <- names_free %in% c("a1", "eta1")
        if (any(slopes)) {
          for (factor in c(2, 0.5)) {
            steeper <- item@par[free]
            steeper[slopes] <- steeper[slopes] * factor
            starts <- c(starts, list(steeper))
          }
        }
        best <- NULL
        for (s0 in starts) {
          s0 <- pmin(pmax(s0, lower), upper)
          fit <- tryCatch(stats::optim(s0, nll, method = "L-BFGS-B", lower = lower, upper = upper,
                                       control = list(maxit = maxit)),
                          error = function(e) NULL)
          if (!is.null(fit) && is.finite(fit$value) && (is.null(best) || fit$value < best$value))
            best <- fit
        }
        if (is.null(best))
          return(NULL)
        if (best$convergence != 0)
          converged <- FALSE
        item@par[free] <- best$par
        start@ParObjects$pars[[i]] <- item
      }

      values <- mirt::mod2values(start)
      on_item <- values$item != "GROUP"
      values$est[on_item] <- FALSE
      group <- !on_item & values$name %in% c("MEAN_1", "COV_11")
      dentype <- private$.densityOption()
      if (identical(dentype, "Gaussian")) {
        values$value[!on_item & values$name == "MEAN_1"] <- mean(theta[known])
        values$value[!on_item & values$name == "COV_11"] <- stats::var(theta[known])
        values$est[group] <- FALSE
      } else if (identical(dentype, "EH")) {
        values$est[group] <- TRUE
      }
      list(pars = values, converged = converged, n = sum(known))
    },


    .keyNumber = function(x) {
      if (is.null(x) || length(x) == 0 || is.na(x[[1]]))
        return(NA_real_)
      text <- gsub("[[:space:]]", "", as.character(x[[1]]))
      if (!nzchar(text))
        return(NA_real_)
      if (grepl("^[A-Za-z]$", text))
        return(as.numeric(utf8ToInt(toupper(text)) - 64L))
      value <- private$.parsNumber(text)
      if (is.null(value) || is.na(value) || value != round(value))
        return(NULL)
      value
    },

    .listItems = function(items) {
      more <- length(items) - 3
      paste0(paste(utils::head(items, 3), collapse = ", "),
             if (more > 0) sprintf(" (and %d more)", more) else "")
    },

    .keyValues = function() {
      items <- private$.asChr(self$options$items)
      texts <- stats::setNames(rep(NA_character_, length(items)), items)
      for (row in self$options$key_table) {
        item <- if (is.null(row$item)) NA_character_ else as.character(row$item)[1]
        if (is.na(item) || !(item %in% items))
          next
        texts[[item]] <- if (is.null(row$key)) NA_character_ else as.character(row$key)[1]
      }
      values <- stats::setNames(rep(NA_real_, length(items)), items)
      bad <- character()
      bad_items <- character()
      letters_used <- FALSE
      for (item in items) {
        value <- private$.keyNumber(texts[[item]])
        if (is.null(value)) {
          bad_items <- c(bad_items, item)
          bad <- c(bad, sprintf("%s (\u2018%s\u2019)", item, trimws(texts[[item]])))
        } else {
          values[[item]] <- value
          if (!is.na(texts[[item]]) && grepl("^[[:space:]]*[A-Za-z][[:space:]]*$", texts[[item]]))
            letters_used <- TRUE
        }
      }
      list(values = values, empty = items[is.na(values) & !(items %in% bad_items)],
           bad = bad, letters = letters_used)
    },

    .keyCache = NULL,

    .scoringKeySingle = function() {
      if (!private$.nested())
        return(NULL)
      private$.keyResult()
    },

    .keyResult = function() {
      if (!is.null(private$.keyCache))
        return(private$.keyCache)
      rows <- tryCatch(nrow(self$data), error = function(e) NULL)
      if (is.null(rows))
        return(NULL)
      result <- private$.computeScoringKey()
      if (rows > 0)
        private$.keyCache <- result
      result
    },

    .keyForSingle = function(itemtype) {
      if (!grepl("NRM$", itemtype))
        return(list())
      key <- private$.keyResult()
      if (is.null(key) || !is.null(key$problem) || is.null(key$key)) list() else list(key = key$key)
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

    .mirtKeySingle = function() {
      key <- private$.scoringKey()
      if (is.null(key) || !is.null(key$problem))
        return(list())
      list(key = key$key)
    },

    .hashText = function(text) {
      codes <- utf8ToInt(text)
      h1 <- 0; h2 <- 0
      for (code in codes) {
        h1 <- (h1 * 31 + code) %% 2147483647
        h2 <- (h2 * 131 + code) %% 2147483629
      }
      sprintf("%08x%08x", as.integer(h1 %% 2^31), as.integer(h2 %% 2^31))
    },

    .keySignatureSingle = function() {
      if (!private$.keyed())
        return("-")
      values <- private$.keyValues()$values
      paste("key", private$.hashText(paste(names(values), values, sep = "=", collapse = "/")))
    },

    .correctProb = function(model, index, theta) {
      Theta <- matrix(theta, ncol = 1)
      key   <- private$.mirtKey()$key
      data  <- model@Data$data
      matrix(vapply(index, function(i) {
        item <- mirt::extract.item(model, i)
        correct <- tryCatch(item@correctcat, error = function(e) NULL)
        if (is.null(correct) || length(correct) != 1 || !is.finite(correct)) {
          cats <- sort(unique(data[!is.na(data[, i]), i]))
          correct <- match(key[i], cats)
        }
        mirt::probtrace(item, Theta)[, correct]
      }, numeric(length(theta))), nrow = length(theta), ncol = length(index))
    },


    .parsMaxCat = 10L,

    .parsDichotomous = list(
      Rasch = "b",
      `2PL` = c("a", "b"),
      `3PL` = c("a", "b", "c"),
      `3PLu` = c("a", "b", "d"),
      `4PL` = c("a", "b", "c", "d"),
      `5PL` = c("a", "b", "c", "d", "e"),
      ideal = c("alpha", "d")
    ),

    .parsRequested = function() isTRUE(self$options$use_fixed) && private$.itemsReady() && !private$.nested() &&
      is.na(private$.variant()),

    .parsTest = function() private$.parsRequested() && identical(as.character(self$options$fixed_mode), "test"),

    .parsCalibrated = function() private$.parsRequested() && identical(as.character(self$options$fixed_mode), "calibrated"),

    .parsUsed = function() private$.parsRequested() && !identical(as.character(self$options$fixed_mode), "test"),

    .parsModel = function() private$.type(),

    .parsPolytomous = function(model = private$.parsModel())
      !(as.character(model) %in% names(private$.parsDichotomous)),

    .parsSI = function() private$.slopeIntercept() && !identical(private$.parsModel(), "ghcm"),

    .parsNcat = function() {
      if (!private$.parsPolytomous())
        return(2L)
      k <- suppressWarnings(as.integer(as.character(self$options$pars_ncat)))
      if (length(k) != 1 || is.na(k)) 2L else min(max(k, 2L), private$.parsMaxCat)
    },

    .parsTableName = function() {
      model <- private$.parsModel()
      base  <- if (private$.parsSI()) paste0(model, "_si") else model
      if (private$.parsPolytomous(model)) paste0("pars_", base, "_", private$.parsNcat())
      else paste0("pars_", base)
    },

    .parsKeys = function(type, ncat, si = private$.parsSI()) {
      k <- seq_len(ncat - 1)
      if (si) {
        if (!private$.parsPolytomous(type))
          return(switch(type,
            Rasch  = "d",
            `2PL`  = c("a", "d"),
            `3PL`  = c("a", "d", "g"),
            `3PLu` = c("a", "d", "u"),
            `4PL`  = c("a", "d", "g", "u"),
            `5PL`  = c("a", "d", "g", "u", "logS"),
            character()))
        return(switch(type,
          graded  = ,
          gpcmIRT = c("a", paste0("d", k)),
          nominal = c("a", paste0("ak", seq_len(max(ncat - 2, 0))), paste0("d", k)),
          character()))
      }
      if (!private$.parsPolytomous(type))
        return(private$.parsDichotomous[[type]])
      switch(type,
        graded  = ,
        gpcmIRT = ,
        ULL     = c("a", paste0("b", k)),
        nominal = c(paste0("a", seq_len(ncat)), paste0("c", seq_len(ncat))),
        ggum    = c("alpha", "delta", paste0("t", k)),
        ghcm    = c("a", "b", paste0("rho", k)),
        character())
    },

    .parsNeeds = function(type, key) {
      if (!private$.parsPolytomous(type) || !grepl("^[a-z]+[0-9]+$", key))
        return(0L)
      k <- as.integer(sub("^[a-z]+", "", key))
      if (identical(type, "nominal") && !private$.parsSI()) k else k + 1L
    },

    .parsTitle = function(key) {
      greek <- c(alpha = "\u03b1", delta = "\u03b4", logS = "ln(e)")
      if (key %in% names(greek))
        return(unname(greek[key]))
      parts <- regmatches(key, regexec("^([a-z]+)([0-9]+)$", key))[[1]]
      if (length(parts) != 3)
        return(key)
      if (identical(parts[2], "rho"))
        parts[2] <- "\u03c1"
      digits <- intToUtf8(0x2080 + as.integer(strsplit(parts[3], "")[[1]]), multiple = TRUE)
      paste0(parts[2], paste(digits, collapse = ""))
    },

    .parsNumber = function(x) {
      if (is.null(x) || length(x) == 0)
        return(NA_real_)
      text <- as.character(x[[1]])
      if (is.na(text))
        return(NA_real_)
      text <- gsub("[[:space:]]", "", text)
      if (!nzchar(text))
        return(NA_real_)
      text <- gsub("\u2212", "-", text, fixed = TRUE)
      text <- gsub(",", ".", text, fixed = TRUE)
      value <- suppressWarnings(as.numeric(text))
      if (length(value) != 1 || !is.finite(value)) NULL else value
    },

    .parsEntries = function() {
      keys  <- private$.parsKeys(private$.parsModel(), private$.parsNcat())
      items <- private$.asChr(self$options$items)
      rows  <- self$options[[private$.parsTableName()]]
      entries  <- list()
      problems <- character()
      for (row in rows) {
        item <- if (is.null(row$item)) NA_character_ else as.character(row$item)[1]
        if (is.na(item) || !(item %in% items) || !is.null(entries[[item]]))
          next
        values <- stats::setNames(rep(NA_real_, length(keys)), keys)
        for (key in keys) {
          value <- private$.parsNumber(row[[key]])
          if (is.null(value))
            problems <- c(problems, sprintf("%s of %s (\u2018%s\u2019) is not a number",
                                            private$.parsTitle(key), item,
                                            as.character(row[[key]])[1]))
          else
            values[[key]] <- value
        }
        entries[[item]] <- values
      }
      list(entries = entries, problems = problems)
    },

    .parsEntered = function() {
      if (!private$.parsUsed())
        return(FALSE)
      entries <- private$.parsEntries()$entries
      any(vapply(entries, function(values) any(!is.na(values)), TRUE))
    },

    .parsSignature = function() {
      if (!private$.parsEntered())
        return("-")
      entries <- private$.parsEntries()$entries
      text <- paste(private$.parsTableName(),
                    paste(vapply(names(entries), function(item) {
                      values <- entries[[item]]
                      paste0(item, "=", paste(ifelse(is.na(values), "", format(values, digits = 15)),
                                              collapse = ";"))
                    }, ""), collapse = "/"))
      codes <- utf8ToInt(text)
      h1 <- 0; h2 <- 0
      for (code in codes) {
        h1 <- (h1 * 31 + code) %% 2147483647
        h2 <- (h2 * 131 + code) %% 2147483629
      }
      sprintf("%s %08x%08x", if (private$.parsCalibrated()) "calibrated" else "fixed",
              as.integer(h1 %% 2^31), as.integer(h2 %% 2^31))
    },

    .parsToMirt = function(type, x, ncat) {
      g <- function(name) if (name %in% names(x)) unname(x[[name]]) else NA_real_
      gs <- function(names) vapply(names, g, 0, USE.NAMES = FALSE)
      k <- seq_len(ncat - 1)
      if (private$.parsSI()) {
        return(switch(type,
          Rasch  = c(d = g("d")),
          `2PL`  = c(a1 = g("a"), d = g("d")),
          `3PL`  = c(a1 = g("a"), d = g("d"), g = g("g")),
          `3PLu` = c(a1 = g("a"), d = g("d"), u = g("u")),
          `4PL`  = c(a1 = g("a"), d = g("d"), g = g("g"), u = g("u")),
          `5PL`  = c(a1 = g("a"), d = g("d"), g = g("g"), u = g("u"), logS = g("logS")),
          graded = ,
          gpcmIRT = stats::setNames(c(g("a"), gs(paste0("d", k))), c("a1", paste0("d", k))),
          nominal = {
            m <- seq_len(max(ncat - 2, 0))
            stats::setNames(c(g("a"), gs(paste0("ak", m)), gs(paste0("d", k))),
                            c("a1", paste0("ak", m), paste0("d", k)))
          },
          NULL))
      }
      switch(type,
        Rasch = c(d = -g("b")),
        `2PL` = ,
        `3PL` = ,
        `4PL` = {
          p <- mirt::traditional2mirt(c(g("a"), g("b"), g("c"), g("d")), "2PL", ncat = 2)
          p[c("a1", "d", if (type != "2PL") "g", if (type == "4PL") "u")]
        },
        `3PLu` = {
          p <- mirt::traditional2mirt(c(g("a"), g("b"), NA_real_, g("d")), "2PL", ncat = 2)
          p[c("a1", "d", "u")]
        },
        `5PL` = c(a1 = g("a"), d = -g("a") * g("b"), g = g("c"), u = g("d"),
                  logS = if (is.na(g("e"))) NA_real_ else log(g("e"))),
        ideal = c(a1 = g("alpha"), d = g("d")),
        graded = mirt::traditional2mirt(c(g("a"), gs(paste0("b", k))), "graded", ncat = ncat),
        gpcmIRT = stats::setNames(c(g("a"), gs(paste0("b", k))), c("a1", paste0("b", k))),
        nominal = mirt::traditional2mirt(c(gs(paste0("a", seq_len(ncat))),
                                           gs(paste0("c", seq_len(ncat)))), "nominal", ncat = ncat),
        ggum = stats::setNames(c(g("alpha"), g("delta"), gs(paste0("t", k))),
                               c("a1", "b1", paste0("t", k))),
        ghcm = stats::setNames(c(g("a"), -g("a") * g("b"), log(gs(paste0("rho", k)))),
                               c("a1", "d", paste0("log_rho", k))),
        ULL = stats::setNames(c(g("a"), gs(paste0("b", k))), c("eta1", paste0("log_lambda", k))),
        NULL)
    },

    .fixedCache = NULL,

    .fixedPars = function() {
      if (!private$.parsUsed() || private$.parsCalibrated())
        return(NULL)
      if (!is.null(private$.fixedCache))
        return(private$.fixedCache)
      result <- private$.computeFixedPars()
      private$.fixedCache <- result
      result
    },

    .computeFixedPars = function() {
      opts  <- self$options
      type  <- private$.mirtType()
      model <- private$.parsModel()
      table_ncat <- private$.parsNcat()
      read  <- private$.parsEntries()
      entries  <- read$entries
      problems <- read$problems

      for (item in names(entries)) {
        values <- entries[[item]]
        if (model %in% c("3PL", "3PLu", "4PL", "5PL")) {
          for (key in intersect(if (private$.parsSI()) c("g", "u") else c("c", "d"), names(values))) {
            if (!is.na(values[[key]]) && (values[[key]] < 0 || values[[key]] > 1))
              problems <- c(problems, sprintf("%s of %s must lie between 0 and 1", key, item))
          }
        }
        if (identical(type, "5PL") && "e" %in% names(values) && !is.na(values[["e"]]) && values[["e"]] <= 0)
          problems <- c(problems, sprintf("e of %s must be greater than 0", item))
        if (identical(model, "ghcm"))
          for (key in grep("^rho[0-9]+$", names(values), value = TRUE))
            if (!is.na(values[[key]]) && values[[key]] <= 0)
              problems <- c(problems, sprintf("%s of %s must be greater than 0", private$.parsTitle(key), item))
      }
      if (length(problems) > 0) {
        more <- length(problems) - 3
        return(list(problem = paste0(
          "The pre-calibrated item parameters cannot be used: ",
          paste(utils::head(problems, 3), collapse = "; "),
          if (more > 0) sprintf(" (and %d more)", more) else "", ".")))
      }

      if (!any(vapply(entries, function(values) any(!is.na(values)), TRUE)))
        return(list(pars = NULL, all = FALSE,
                    notes = "No pre-calibrated item parameters were entered; all parameters were estimated."))

      data <- private$.modelData()
      sv <- tryCatch(suppressWarnings(suppressMessages(
        mirt::mirt(data, model = 1, itemtype = type,
                   method = opts$estimator, dentype = private$.dentype(),
                   technical = private$.technical(), pars = "values"))),
        error = function(e) NULL)
      if (is.null(sv))
        return(list(pars = NULL, all = FALSE, notes = character()))

      ncats <- apply(data, 2, function(x) length(unique(x[!is.na(x)])))
      names(ncats) <- private$.asChr(opts$items)
      free <- sv$est & sv$item != "GROUP"

      unused  <- character()
      ignored <- character()
      larger  <- character()
      for (item in names(entries)) {
        values <- entries[[item]]
        ncat   <- unname(ncats[item])
        if (is.na(ncat) || ncat < 2)
          next
        has <- vapply(names(values), function(key) private$.parsNeeds(model, key) <= ncat, TRUE)
        extra <- names(values)[!has & !is.na(values)]
        if (length(extra) > 0)
          ignored <- c(ignored, sprintf("%s (%s)", item,
                                        paste(vapply(extra, private$.parsTitle, ""), collapse = ", ")))
        values <- values[has]
        if (private$.parsPolytomous(model) && ncat > table_ncat)
          larger <- c(larger, item)

        converted <- private$.parsToMirt(model, values, ncat)
        if (is.null(converted))
          next
        fixed <- sort(names(converted)[!is.na(converted)])
        lost  <- character()
        for (key in names(values)[!is.na(values)]) {
          without <- values
          without[[key]] <- NA_real_
          again <- private$.parsToMirt(model, without, ncat)
          if (identical(sort(names(again)[!is.na(again)]), fixed))
            lost <- c(lost, key)
        }
        if (length(lost) > 0)
          unused <- c(unused, sprintf("%s (%s)", item,
                                      paste(vapply(lost, private$.parsTitle, ""), collapse = ", ")))

        index <- which(sv$item == item & sv$name %in% fixed)
        sv$value[index] <- unname(converted[sv$name[index]])
        sv$est[index]   <- FALSE
      }

      n_free  <- sum(free)
      n_fixed <- sum(free & !sv$est)
      notes <- if (n_fixed == n_free)
        sprintf("All %d item parameters were fixed at the pre-calibrated values.", n_free)
      else
        sprintf("%d of the %d item parameters were fixed at the pre-calibrated values; the others were estimated.",
                n_fixed, n_free)
      if (n_fixed > 0 && !private$.latentFree())
        notes <- c(notes, paste0("The latent trait has ", private$.latentText(), ". Choose \"Estimated freely\" under Latent means and variances ",
                                 "to estimate them in this sample."))
      if (length(unused) > 0) {
        why <- if (identical(type, "nominal"))
          paste0("In mirt's parameterization the slopes and intercepts are relative to the first ",
                 "category, so a\u2096 can only be fixed together with a\u2081 and the last a, and ",
                 "c\u2096 together with c\u2081")
        else if (identical(type, "gpcm"))
          paste0("In mirt's slope-intercept form the intercept of category k is \u2212a\u00b7(b\u2081 + \u2026 + b\u2096), ",
                 "so a threshold b can only be fixed together with the slope a of the item and the ",
                 "thresholds before it")
        else
          paste0("In mirt's slope-intercept form (intercept = \u2212a\u00b7b) a threshold b can only ",
                 "be fixed together with the slope a of the item")
        notes <- c(notes, sprintf("These values could not be used, the parameters were estimated instead: %s. %s.",
                                  paste(unused, collapse = "; "), why))
      }
      if (length(ignored) > 0)
        notes <- c(notes, sprintf("Values of parameters that an item does not have (it has fewer response categories) were ignored: %s.",
                                  paste(ignored, collapse = "; ")))
      if (length(larger) > 0)
        notes <- c(notes, sprintf(paste0("%s %s more response categories than the table (%d), whose columns ",
                                          "follow the levels of the items; the parameters of the higher categories ",
                                          "were estimated. Give items without levels (continuous variables) the ",
                                          "measure type Ordinal so that their categories are known."),
                                  paste(larger, collapse = ", "),
                                  if (length(larger) == 1) "has" else "have", table_ncat))

      latent <- c(mean = FALSE, var = FALSE)
      if (n_fixed > 0 && private$.latentFree()) {
        by_user <- free & !sv$est
        slope    <- any(by_user & sv$name == "a1")
        location <- any(by_user & grepl("^(d|d[0-9]+|b[0-9]+)$", sv$name))
        group    <- sv$item == "GROUP"
        if (private$.densityOption() %in% c("Gaussian", "EH")) {
          if (location)
            sv$est[group & sv$name == "MEAN_1"] <- TRUE
          if (slope)
            sv$est[group & sv$name == "COV_11"] <- TRUE
        }
        latent <- c(mean = any(group & sv$name == "MEAN_1" & sv$est),
                    var  = any(group & sv$name == "COV_11" & sv$est))
      }

      list(pars = if (n_fixed > 0) sv else NULL, notes = notes,
           all = n_fixed > 0 && n_fixed == n_free, latent = latent)
    },


    .calibratedK = function(entries, items) {
      model <- private$.parsModel()
      width <- if (private$.parsPolytomous(model)) max(private$.parsNcat(), 2L) else 2L
      K <- stats::setNames(rep(NA_integer_, length(items)), items)
      missing <- character()
      incomplete <- character()
      for (item in items) {
        values <- entries[[item]]
        if (is.null(values) || all(is.na(values))) {
          missing <- c(missing, item)
          next
        }
        given <- names(values)[!is.na(values)]
        for (k in seq_len(width)[-1]) {
          if (setequal(given, private$.parsKeys(model, k))) {
            K[[item]] <- k
            break
          }
        }
        if (is.na(K[[item]]))
          incomplete <- c(incomplete, item)
      }
      list(K = K, missing = missing, incomplete = incomplete)
    },

    .calibratedCodes = function(K) {
      items <- private$.asChr(self$options$items)
      raw <- private$.modelData()
      raw <- matrix(as.numeric(raw), nrow = nrow(raw), ncol = ncol(raw), dimnames = list(NULL, items))
      lowest <- stats::setNames(rep(NA_real_, length(items)), items)
      options <- vector("list", length(items))
      for (j in seq_along(items)) {
        x <- self$data[[items[j]]]
        levels_x <- if (is.factor(x)) suppressWarnings(as.numeric(levels(x)[!is.na(private$.responseText(levels(x)))])) else numeric()
        seen <- raw[!is.na(raw[, j]), j]
        if (length(levels_x) > 0 && all(is.finite(levels_x))) {
          lowest[j] <- min(levels_x)
        } else if (length(seen) > 0 && max(seen) - min(seen) + 1 >= K[[j]]) {
          lowest[j] <- min(seen)
        } else {
          window <- if (length(seen) > 0) seq(max(seen) - K[[j]] + 1, min(seen)) else c(0, 1)
          possible <- intersect(c(0, 1), window)
          if (length(possible) == 0)
            lowest[j] <- if (length(seen) > 0) min(seen) else 0
          else if (length(possible) == 1)
            lowest[j] <- possible
          else
            options[[j]] <- possible
        }
      }
      guessed <- items[vapply(options, Negate(is.null), TRUE)]
      if (length(guessed) > 0) {
        known <- lowest[!is.na(lowest) & lowest %in% c(0, 1)]
        convention <- if (length(known) > 0) as.numeric(names(which.max(table(known))))[1] else 0
        for (j in which(vapply(options, Negate(is.null), TRUE)))
          lowest[j] <- if (convention %in% options[[j]]) convention else min(options[[j]])
      }
      shifted <- sweep(raw, 2, lowest)
      bad <- vapply(seq_along(items), function(j) {
        x <- shifted[!is.na(shifted[, j]), j]
        any(x < 0 | x > K[[j]] - 1 | x != round(x))
      }, TRUE)
      list(lowest = lowest, data = shifted, bad = items[bad], guessed = guessed)
    },

    .calibratedModel = function() {
      invalid <- function(text) list(status = "invalid", model = NULL, message = text)
      listed <- function(x) paste(utils::head(x, 4), collapse = ", ")
      more <- function(x) if (length(x) > 4) sprintf(" (and %d more)", length(x) - 4) else ""
      opts  <- self$options
      type  <- private$.mirtType()
      model <- private$.parsModel()
      items <- private$.asChr(opts$items)

      read <- private$.parsEntries()
      problems <- read$problems
      entries <- read$entries
      for (item in names(entries)) {
        values <- entries[[item]]
        if (model %in% c("3PL", "3PLu", "4PL", "5PL")) {
          for (key in intersect(if (private$.parsSI()) c("g", "u") else c("c", "d"), names(values)))
            if (!is.na(values[[key]]) && (values[[key]] < 0 || values[[key]] > 1))
              problems <- c(problems, sprintf("%s of %s must lie between 0 and 1", key, item))
        }
        if (identical(model, "5PL") && "e" %in% names(values) && !is.na(values[["e"]]) && values[["e"]] <= 0)
          problems <- c(problems, sprintf("e of %s must be greater than 0", item))
      }
      if (length(problems) > 0)
        return(invalid(paste0("The calibrated item parameters cannot be used: ",
                              paste(utils::head(problems, 3), collapse = "; "),
                              if (length(problems) > 3) sprintf(" (and %d more)", length(problems) - 3) else "", ".")))

      sizes <- private$.calibratedK(entries, items)
      if (length(sizes$missing) > 0 || length(sizes$incomplete) > 0)
        return(invalid(paste0(
          "The calibrated item parameters need a value for every parameter of every item. ",
          if (length(sizes$missing) > 0)
            sprintf("No values were entered for %s%s. ", listed(sizes$missing), more(sizes$missing)),
          if (length(sizes$incomplete) > 0)
            sprintf(paste0("The values of %s%s are not a complete set of parameters (the number of response categories of an ",
                           "item follows from the cells that are filled)."),
                    listed(sizes$incomplete), more(sizes$incomplete)))))
      K <- sizes$K

      codes <- private$.calibratedCodes(K)
      if (length(codes$bad) > 0)
        return(invalid(sprintf(paste0("The responses of %s%s do not fit the number of response categories of the parameters ",
                                      "(whole numbers from the lowest category up, %s)."),
                               listed(codes$bad), more(codes$bad),
                               paste(sprintf("%s: %d categories from %s", codes$bad[1:min(2, length(codes$bad))],
                                             K[codes$bad[1:min(2, length(codes$bad))]],
                                             format(codes$lowest[codes$bad[1:min(2, length(codes$bad))]])),
                                     collapse = "; "))))

      data0 <- codes$data
      customK <- as.integer(unname(K))
      sv <- tryCatch(suppressWarnings(suppressMessages(
        mirt::mirt(data0, model = private$.mirtModel(), itemtype = type, pars = "values",
                   dentype = private$.dentype(), technical = list(customK = customK)))),
        error = function(e) NULL)
      if (is.null(sv))
        return(invalid("The model could not be set up for the selected items and the calibrated item parameters."))

      free <- sv$est & sv$item != "GROUP"
      assigned <- rep(FALSE, nrow(sv))
      for (item in items) {
        converted <- private$.parsToMirt(model, entries[[item]], K[[item]])
        if (is.null(converted))
          return(invalid(sprintf("The calibrated item parameters of %s cannot be used with this model.", item)))
        known <- names(converted)[!is.na(converted)]
        if (any(!is.finite(converted[known])))
          return(invalid(sprintf("The values of %s cannot be used.", item)))
        index <- which(sv$item == item & sv$name %in% known)
        sv$value[index] <- unname(converted[sv$name[index]])
        assigned[index] <- TRUE
      }
      unset <- unique(sv$item[free & !assigned])
      if (length(unset) > 0)
        return(invalid(sprintf(paste0("The values entered do not give every parameter of %s%s. In mirt's slope-intercept form the ",
                                      "intercept is -a*b, so a difficulty needs the slope of its item."), listed(unset), more(unset))))
      sv$est <- FALSE
      prior <- private$.latentValues()
      sv$value[sv$item == "GROUP" & sv$name == "MEAN_1"] <- prior[["mean"]]
      sv$value[sv$item == "GROUP" & sv$name == "COV_11"] <- prior[["var"]]

      fitted <- private$.fitModel(type, pars = sv, model = private$.mirtModel(), data = data0, null = FALSE,
                                  customK = customK)
      if (is.null(fitted))
        return(list(status = "error", model = NULL))
      fitted@Data$mins <- unname(codes$lowest)

      notes <- c(
        paste0("The item parameters are the calibrated values entered in the table: nothing was estimated from the data. ",
               "The latent trait has a normal distribution with ", private$.latentText(), ", the prior of the EAP and MAP ",
               "ability estimates, which are computed for the persons in the data. The tests and plots of fit, the ",
               "comparisons of models and the plots that show the distribution of the persons need a model that was ",
               "estimated from the data, so they are not available."),
        if (length(codes$guessed) > 0)
          sprintf(paste0("The lowest response category of %s%s could not be told from the responses, which do not show all ",
                         "the categories: it was taken to be 0 or 1 as for the other items (0 if there are none). Give the ",
                         "variables the measure type Ordinal so that their categories are known."),
                  listed(codes$guessed), more(codes$guessed)))
      list(status = "ok", model = fitted, mirtType = private$.fitKey(),
           fixed = list(notes = notes, all = TRUE), calibrated = list(K = K, lowest = codes$lowest))
    },


    .computeWald = function(fitted_model) {
      problem <- function(text) list(problem = text)
      opts <- self$options
      if (!is.null(private$.knownThetaVar()))
        return(problem("The test is not available when fixed ability estimates are used."))
      if (identical(private$.densityOption(), "Davidian"))
        return(problem("The test is not available for a Davidian curve latent distribution density."))

      read <- private$.parsEntries()
      entries <- read$entries
      issues <- read$problems
      model <- private$.parsModel()
      for (item in names(entries)) {
        values <- entries[[item]]
        if (identical(model, "5PL") && "e" %in% names(values) && !is.na(values[["e"]]) && values[["e"]] <= 0)
          issues <- c(issues, sprintf("e of %s must be greater than 0", item))
      }
      if (length(issues) > 0)
        return(problem(paste0("The item parameter values cannot be used: ",
                              paste(utils::head(issues, 3), collapse = "; "),
                              if (length(issues) > 3) sprintf(" (and %d more)", length(issues) - 3) else "", ".")))
      if (!any(vapply(entries, function(values) any(!is.na(values)), TRUE)))
        return(problem("No item parameter values were entered."))

      se <- private$.getSEModel(fitted_model)
      if (!identical(se$status, "ok") || is.null(se$model))
        return(problem(paste0("The standard errors could not be computed for the selected model, data, ",
                              "estimation algorithm or standard error type, so the test is not available. ",
                              "Try another standard error type.")))
      sv <- tryCatch(mirt::mod2values(se$model), error = function(e) NULL)
      if (is.null(sv))
        return(problem("The parameters of the model could not be read."))

      data  <- private$.modelData()
      ncats <- apply(data, 2, function(x) length(unique(x[!is.na(x)])))
      names(ncats) <- private$.asChr(opts$items)
      table_ncat <- private$.parsNcat()

      hypotheses <- character()
      tested <- 0L; items_tested <- character()
      unused <- character(); ignored <- character(); larger <- character(); fixed_in_model <- character()
      for (item in names(entries)) {
        values <- entries[[item]]
        ncat   <- unname(ncats[item])
        if (is.na(ncat) || ncat < 2)
          next
        has <- vapply(names(values), function(key) private$.parsNeeds(model, key) <= ncat, TRUE)
        extra <- names(values)[!has & !is.na(values)]
        if (length(extra) > 0)
          ignored <- c(ignored, sprintf("%s (%s)", item, paste(vapply(extra, private$.parsTitle, ""), collapse = ", ")))
        values <- values[has]
        if (private$.parsPolytomous(model) && ncat > table_ncat)
          larger <- c(larger, item)

        converted <- private$.parsToMirt(model, values, ncat)
        if (is.null(converted))
          next
        known <- sort(names(converted)[!is.na(converted)])
        lost  <- character()
        for (key in names(values)[!is.na(values)]) {
          without <- values
          without[[key]] <- NA_real_
          again <- private$.parsToMirt(model, without, ncat)
          if (identical(sort(names(again)[!is.na(again)]), known))
            lost <- c(lost, key)
        }
        if (length(lost) > 0)
          unused <- c(unused, sprintf("%s (%s)", item, paste(vapply(lost, private$.parsTitle, ""), collapse = ", ")))

        for (name in known) {
          value <- unname(converted[[name]])
          if (!is.finite(value))
            return(problem(sprintf("The value of %s for %s cannot be used.", name, item)))
          row <- which(sv$item == item & sv$name == name)
          if (length(row) != 1 || !isTRUE(sv$est[row])) {
            fixed_in_model <- c(fixed_in_model, sprintf("%s (%s)", item, name))
            next
          }
          hypotheses <- c(hypotheses, sprintf("%s.%d = %.12f", name, as.integer(sv$parnum[row]), value))
          tested <- tested + 1L
          items_tested <- union(items_tested, item)
        }
      }

      notes <- character()
      if (length(unused) > 0)
        notes <- c(notes, sprintf(
          "These values could not be tested on their own, because the parameters of mirt that depend on them also depend on an empty cell: %s. In mirt's slope-intercept form the intercept is -a·b, so a difficulty b can only be tested together with the slope a of the item.",
          paste(unused, collapse = "; ")))
      if (length(ignored) > 0)
        notes <- c(notes, sprintf("Values of parameters that an item does not have (it has fewer response categories) were ignored: %s.",
                                  paste(ignored, collapse = "; ")))
      if (length(larger) > 0)
        notes <- c(notes, sprintf("%s %s more response categories than the table (%d): the parameters of the higher categories were not tested.",
                                  paste(larger, collapse = ", "), if (length(larger) == 1) "has" else "have", table_ncat))
      if (length(fixed_in_model) > 0)
        notes <- c(notes, sprintf("Parameters that are fixed in the model cannot be tested: %s.", paste(fixed_in_model, collapse = "; ")))
      if (length(hypotheses) == 0)
        return(problem(paste(c("No parameter could be tested with the values entered.", notes), collapse = " ")))

      test <- tryCatch(suppressWarnings(mirt::wald(se$model, hypotheses)), error = function(e) e)
      if (inherits(test, "error"))
        return(problem(sprintf("The Wald test could not be computed (mirt: %s).", sub("[[:space:]]+$", "", conditionMessage(test)))))
      test <- as.data.frame(test)
      W <- as.numeric(test$W)[1]; df <- as.numeric(test$df)[1]; p <- as.numeric(test$p)[1]
      if (!is.finite(W) || !is.finite(df))
        return(problem("The Wald test could not be computed (the covariance matrix of the parameters is singular)."))

      lead <- sprintf("Joint Wald test of %d parameter%s of %d item%s: the hypothesis is that they equal the values entered in the table.",
                      tested, if (tested == 1) "" else "s", length(items_tested), if (length(items_tested) == 1) "" else "s")
      list(W = W, df = df, p = p, note = if (length(notes)) paste(notes, collapse = " ") else NULL)
    },

    .thrEquiStep = function() switch(private$.mirtType(), graded = "graded", gpcmIRT = "gpcmIRT", gpcm = "gpcm", Rasch = "gpcm", NULL),

    .fillThrEqui = function(fitted_model) {
      if (!isTRUE(self$options$thr_equi))
        return()
      table <- private$.res()$ThrEqui
      if (is.null(table) || table$rowCount > 0)
        return()
      multi <- inherits(fitted_model, "MultipleGroupClass")
      try(table$getColumn("group")$setVisible(multi), silent = TRUE)
      kind <- private$.thrEquiStep()
      if (is.null(kind) || isTRUE(self$options$use_nested)) {
        table$setNote("model", "The test is available for the graded response model, the 1PL (partial credit) model and the generalized partial credit model.")
        return()
      }
      items <- private$.asChr(self$options$thr_items)
      if (length(items) == 0) {
        table$setNote("items", "Put the items to test in \"Items to test\".")
        return()
      }
      se <- private$.getSEModel(fitted_model)
      if (!identical(se$status, "ok") || is.null(se$model)) {
        table$setNote("se", "The standard errors could not be computed for the selected model, data, estimation algorithm or standard error type, so the test is not available.")
        return()
      }
      m <- se$model
      V <- tryCatch(mirt::vcov(m), error = function(e) NULL)
      if (is.null(V)) {
        table$setNote("se", "The covariance matrix of the parameters is not available.")
        return()
      }
      col_of <- integer()
      for (j in seq_along(colnames(V))) {
        parts <- strsplit(colnames(V)[j], ".", fixed = TRUE)[[1]]
        nums <- suppressWarnings(as.integer(parts[-1]))
        nums <- nums[is.finite(nums)]
        col_of[as.character(nums)] <- j
      }
      sv <- mirt::mod2values(m)
      groups <- unique(sv$group[sv$item %in% items])
      few <- character(); fixed <- character()
      fmt <- function(x) paste(vapply(x, function(v) private$.fmtNumber(v), ""), collapse = ", ")
      for (g in groups) for (it in items) {
        v <- sv[sv$group == g & sv$item == it, , drop = FALSE]
        if (nrow(v) == 0) next
        stepname <- if (kind == "gpcmIRT") "b" else "d"
        nm <- grep(paste0("^", stepname, "[0-9]+$"), v$name, value = TRUE)
        nm <- nm[order(as.integer(substring(nm, 2)))]
        if (kind == "gpcm") nm <- nm[nm != "d0"]
        if (length(nm) < 3) { few <- union(few, it); next }
        val <- stats::setNames(v$value[match(nm, v$name)], nm)
        pn <- v$parnum[match(nm, v$name)]
        if (!all(v$est[match(nm, v$name)])) { fixed <- union(fixed, it); next }
        slopes <- v$value[grepl("^a[0-9]+$", v$name)]
        a <- if (kind == "gpcm" && length(slopes) == 0) 1 else sqrt(sum(slopes^2))
        n <- length(nm)
        if (kind == "graded") {
          b <- -val / a
          L <- t(vapply(seq_len(n - 2), function(k) { r <- numeric(n); r[k:(k + 2)] <- c(1, -2, 1); r }, numeric(n)))
        } else if (kind == "gpcmIRT") {
          b <- val
          L <- t(vapply(seq_len(n - 2), function(k) { r <- numeric(n); r[k:(k + 2)] <- c(1, -2, 1); r }, numeric(n)))
        } else {
          b <- -diff(c(0, val)) / a
          L <- t(vapply(seq_len(n - 2), function(k) {
            r <- numeric(n + 1); r[k:(k + 3)] <- c(-1, 3, -3, 1); r[-1] }, numeric(n)))
        }
        L <- matrix(L, ncol = n)
        cols <- col_of[as.character(pn)]
        if (any(is.na(cols))) { fixed <- union(fixed, it); next }
        Vi <- V[cols, cols, drop = FALSE]
        est <- as.numeric(L %*% val)
        S <- L %*% Vi %*% t(L)
        W <- tryCatch(as.numeric(t(est) %*% solve(S, est)), error = function(e) NA_real_)
        df <- nrow(L)
        p <- if (is.finite(W)) stats::pchisq(W, df, lower.tail = FALSE) else NA_real_
        table$addRow(rowKey = paste(g, it, sep = "|"),
                     values = c(private$.tidyValues(list(W = W, df = df, p = p, cv = { dd <- diff(b); if (abs(mean(dd)) > 1e-10) stats::sd(dd) / abs(mean(dd)) else NA_real_ })),
                                list(group = g, item = it)))
      }
      notes <- c(
        if (length(few)) sprintf("Not tested (fewer than four categories): %s.", paste(few, collapse = ", ")),
        if (length(fixed)) sprintf("Not tested (thresholds fixed): %s.", paste(fixed, collapse = ", ")))
      for (i in seq_along(notes)) table$setNote(paste0("n", i), notes[i])
    },

    .fillWaldTest = function(fitted_model) {
      if (!private$.parsTest())
        return()
      table <- private$.res()$WaldTest
      if (isTRUE(table$state$done))
        return()
      result <- private$.computeWald(fitted_model)
      if (!is.null(result$problem)) {
        if (length(table$rowKeys) > 0)
          table$deleteRows()
        table$setState(list(done = TRUE, problem = result$problem))
        return()
      }
      table$setRow(rowKey = "W",  values = private$.tidyValues(list(stat = "W",  value = result$W)))
      table$setRow(rowKey = "df", values = private$.tidyValues(list(stat = "df", value = result$df)))
      table$setRow(rowKey = "p",  values = list(stat = "p",  value = private$.fmtP(result$p)))
      table$setState(list(done = TRUE, note = result$note))
    },

    .commonSlope = function(itemtype, model = private$.mirtModel()) {
      if (TRUE) return(FALSE)
      !is.function(private$.desGroupVar) &&
      identical(itemtype, "Rasch") && !(private$.latentFree() && private$.latentAllowed()) && !private$.parsUsed() &&
        is.null(private$.knownThetaVar()) && is.numeric(model) && length(model) == 1 && model == 1
    },

    .commonSlopeArgs = function(pars) {
      if (!is.data.frame(pars))
        return(NULL)
      slopes <- pars$name == "a1" & pars$item != "GROUP"
      pars$est[slopes] <- TRUE
      values <- private$.latentValues()
      for (name in c("MEAN_1", "COV_11")) {
        index <- pars$item == "GROUP" & pars$name == name
        pars$est[index] <- FALSE
        pars$value[index] <- if (name == "MEAN_1") values[["mean"]] else values[["var"]]
      }
      list(pars = pars, constrain = list(pars$parnum[slopes]))
    },

    .lastFitError = NULL,
    .fitModelSingle = function(itemtype, pars = NULL, model = 1, data = private$.modelData(), null = TRUE, more = 1,
                         customK = NULL) {
      technical <- if (is.null(customK)) private$.technical() else list(customK = customK)
      if (more != 1 && !is.null(technical$NCYCLES))
        technical$NCYCLES <- ceiling(technical$NCYCLES * more)
      args <- list(data,
                   model = model,
                   itemtype = itemtype,
                   calcNull = null,
                   method = if (is.null(customK)) self$options$estimator else "EM",
                   dentype = private$.dentype(),
                   technical = technical)
      if (!is.null(customK))
        args <- c(args, list(TOL = NA, SE = FALSE))
      else
        args <- c(args, private$.tolArgs(), private$.optimArgs())
      private$.lastFitError <- NULL
      args <- c(args, private$.keyFor(itemtype))
      if (!is.null(pars))
        args$pars <- pars
      if (is.null(customK) && private$.commonSlope(itemtype, model)) {
        table <- if (is.data.frame(pars)) pars
                 else tryCatch(suppressWarnings(suppressMessages(do.call(mirt::mirt, c(args[names(args) != "pars"], list(pars = "values"))))),
                               error = function(e) NULL)
        cs <- private$.commonSlopeArgs(table)
        if (!is.null(cs)) {
          args$pars <- cs$pars
          args$constrain <- cs$constrain
        }
      }
      tryCatch({
        do.call(mirt::mirt, args)
      }, error = function(e) {
        private$.lastFitError <- conditionMessage(e)
        return(NULL)
      })
    },

    .fitErrorText = function() {
      text <- private$.lastFitError
      if (is.null(text) || !nzchar(trimws(text)))
        return("")
      text <- trimws(gsub("[[:space:]]+", " ", text))
      if (nchar(text) > 200)
        text <- paste0(substr(text, 1, 197), "...")
      paste0(" mirt said: ", text, if (grepl("[.!?]$", text)) "" else ".")
    },

    .dropStaleModel = function() {
      state <- private$.res()$modelState$state
      if (is.null(state) || identical(state$mirtType, private$.fitKey()))
        return()
      private$.res()$modelState$setState(NULL)
      private$.res()$seModelState$setState(NULL)
      private$.res()$seModelState2$setState(NULL)
      private$.res()$seModelState3$setState(NULL)
      private$.res()$comparisonState$setState(NULL)
    },

    .getModelSingle = function() {
      holder <- private$.res()$modelState
      cached <- holder$state
      if (!is.null(cached))
        return(cached)

      private$.modelRefitted <- TRUE

      if (as.character(self$options$itemtype) == "ghcm" && utils::packageVersion("mirt") < "1.44") {
        value <- list(status = "invalid", model = NULL,
                      message = sprintf(paste0("The hyperbolic cosine models need mirt 1.44 or later (mirt %s is installed). ",
                                               "Update the package mirt."), as.character(utils::packageVersion("mirt"))))
        holder$setState(value)
        return(value)
      }

      if (private$.nested() && isTRUE(self$options$use_fixed)) {
        value <- list(status = "invalid", model = NULL,
                      message = paste0("\"Use nested logistic model\" and \"Use fixed item ",
                                       "parameters\" cannot be used together. Untick one of them."))
        holder$setState(value)
        return(value)
      }
      if (private$.nested() || private$.binaryScoring()) {
        key <- if (private$.nested()) private$.scoringKey() else private$.keyResult()
        if (!is.null(key$problem)) {
          value <- list(status = "invalid", model = NULL, message = key$problem)
          holder$setState(value)
          return(value)
        }
      }

      variant <- private$.variant()
      if (!is.na(variant)) {
        why <- if (isTRUE(self$options$use_fixed))
          "\"Use fixed item parameters\" cannot be used with the restrictive model versions. Untick one of them."
        else if (!is.null(private$.knownThetaVar()) && variant %in% private$.sharedVariants)
          sprintf("Fixed ability estimates cannot be used with the %s (its parameters are shared by the items).", private$.modelNames[[variant]])
        else
          private$.variantProblem(variant)
        if (!is.null(why)) {
          value <- list(status = "invalid", model = NULL, message = why)
          holder$setState(value)
          return(value)
        }
      }

      if (private$.parsUsed() && !is.null(private$.knownThetaVar())) {
        value <- list(status = "invalid", model = NULL,
                      message = paste0("\"Use fixed item parameters\" and \"Use fixed ability ",
                                       "estimates\" cannot be used together. Untick one of them."))
        holder$setState(value)
        return(value)
      }

      known <- private$.knownTheta()
      if (!is.null(known$problem)) {
        value <- list(status = "invalid", model = NULL, message = known$problem)
        holder$setState(value)
        return(value)
      }

      if (private$.parsCalibrated()) {
        value <- private$.calibratedModel()
        holder$setState(value)
        return(value)
      }

      fixed <- private$.fixedPars()
      if (!is.null(fixed$problem)) {
        value <- list(status = "invalid", model = NULL, message = fixed$problem)
        holder$setState(value)
        return(value)
      }

      pars <- private$.latentPars(fixed$pars)
      known_fit <- NULL
      if (!is.null(known$values)) {
        known_fit <- private$.knownThetaPars(known$values, pars)
        if (is.null(known_fit)) {
          value <- list(status = "error", model = NULL)
          holder$setState(value)
          return(value)
        }
        pars <- known_fit$pars
      }

      fitted <- private$.fitModel(private$.mirtType(), pars = pars, model = private$.mirtModel())

      status <- "ok"
      if (is.null(fitted)) {
        status <- "error"
      } else if (!is.null(known_fit) && !isTRUE(known_fit$converged)) {
        status <- "noconv"
      } else {
        converged <- tryCatch({
          mirt::extract.mirt(fitted, "converged")
        }, error = function(e) {
          TRUE
        })
        if (!isTRUE(converged))
          status <- "noconv"
      }

      value <- list(status = status,
                    model = if (identical(status, "ok")) fitted else NULL,
                    mirtType = private$.fitKey())
      if (identical(status, "error"))
        value$why <- private$.fitErrorText()
      if (identical(status, "ok") && private$.nested()) {
        used <- tryCatch(private$.keyResult(), error = function(e) NULL)
        if (!is.null(used) && is.null(used$problem) && !is.null(used$key))
          value$scoringKey <- list(key = used$key, keys = used$keys)
      }
      if (!is.null(fixed))
        value$fixed <- list(notes = fixed$notes, all = isTRUE(fixed$all))
      if (!is.null(known_fit))
        value$known <- list(n = known_fit$n)
      holder$setState(value)
      value
    },


    .latentForced = function() {
      private$.type() %in% c("Rasch", "rsm", "pcm", "gum") && !private$.unipolar() &&
        is.null(private$.knownThetaVar())
    },

    .latentAllowed = function() {
      if (private$.unipolar() || !is.null(private$.knownThetaVar()) || private$.parsCalibrated())
        return(FALSE)
      private$.latentForced() || identical(private$.variant(), "hcm") || (private$.parsUsed() && private$.parsEntered())
    },

    .latentFree = function() identical(as.character(self$options$latent_pars), "free"),

    .latentValues = function() {
      standard <- c(mean = 0, var = 1)
      if (private$.unipolar() || !is.null(private$.knownThetaVar()))
        return(standard)
      m <- suppressWarnings(as.numeric(gsub(",", ".", as.character(self$options$latent_mean), fixed = TRUE)))
      v <- suppressWarnings(as.numeric(gsub(",", ".", as.character(self$options$latent_var), fixed = TRUE)))
      c(mean = if (length(m) == 1 && is.finite(m)) m else 0, var = if (length(v) == 1 && is.finite(v) && v > 0) v else 1)
    },

    .latentShifted = function() any(private$.latentValues() != c(0, 1)),

    .latentWanted = function() {
      TRUE
    },

    .latentText = function() {
      v <- private$.latentValues()
      sprintf("mean %s and variance %s", format(unname(v["mean"]), trim = TRUE), format(unname(v["var"]), trim = TRUE))
    },

    .latentDefaults = function() {
      args <- list(private$.modelData(), model = private$.mirtModel(), itemtype = private$.mirtType(),
                   method = self$options$estimator, dentype = private$.dentype(), technical = private$.technical(),
                   pars = "values")
      tryCatch(suppressWarnings(suppressMessages(do.call(mirt::mirt, args))), error = function(e) NULL)
    },

    .latentPars = function(pars = NULL) {
      if (private$.latentFree() && identical(private$.variant(), "hcm") &&
          private$.densityOption() %in% c("Gaussian", "EH")) {
        table <- if (is.null(pars)) private$.latentDefaults() else pars
        if (is.null(table))
          return(pars)
        table$est[table$item == "GROUP" & table$name == "COV_11"] <- TRUE
        return(table)
      }
      return(pars)
      if (FALSE)
        return(pars)
      table <- if (is.null(pars)) private$.latentDefaults() else pars
      if (is.null(table))
        return(pars)
      group <- table$item == "GROUP"
      values <- private$.latentValues()
      for (name in c("MEAN_1", "COV_11")) {
        index <- group & table$name == name
        table$est[index]   <- FALSE
        table$value[index] <- if (name == "MEAN_1") values[["mean"]] else values[["var"]]
      }
      table
    },

    .fillLatentParsSingle = function(fitted_model) {
      if (!private$.latentWanted())
        return()
      table <- private$.res()$LatentPars
      if (!private$.needsValue(table, "mean", "value"))
        return()
      values <- tryCatch(mirt::mod2values(fitted_model), error = function(e) NULL)
      if (is.null(values))
        return()
      group <- values$item == "GROUP"
      get   <- function(name, column) {
        v <- values[[column]][group & values$name == name]
        if (length(v) == 0) NA else v[1]
      }
      table$setRow(rowKey = "mean", values = private$.tidyValues(
        list(name = private$.latentLabels[["mean"]], value = get("MEAN_1", "value"))))
      table$setRow(rowKey = "var",  values = private$.tidyValues(
        list(name = private$.latentLabels[["var"]], value = get("COV_11", "value"))))
      not_estimated <- c(if (!isTRUE(get("MEAN_1", "est"))) paste0("mean (fixed at ", format(get("MEAN_1", "value"), trim = TRUE), ")"),
                         if (!isTRUE(get("COV_11", "est"))) paste0("variance (fixed at ", format(get("COV_11", "value"), trim = TRUE), ")"))
      if (private$.latentForced() && !(private$.parsUsed() && private$.parsEntered())) {
        table$setNote("latent", NULL)
        return()
      }
      table$setNote("latent", NULL)
    },


    .ciLevel = function() {
      level <- suppressWarnings(as.numeric(self$options$ci_level))
      if (length(level) != 1 || !is.finite(level) || level <= 0 || level >= 100)
        return(NULL)
      level
    },

    .ciImpossible = function() {
      identical(private$.densityOption(), "Davidian") || !is.null(private$.knownThetaVar()) ||
        private$.parsCalibrated() ||
        (isTRUE(private$.res()$modelState$state$fixed$all) && private$.parsUsed())
    },

    .ciWanted = function() {
      isTRUE(self$options$coef_ci) && !is.null(private$.ciLevel()) && !private$.ciImpossible()
    },

    .seWanted = function() {
      isTRUE(self$options$coef_se) && !isTRUE(self$options$coef_ci) && !private$.ciImpossible()
    },

    .limitsWanted = function() private$.ciWanted() || private$.seWanted(),

    .ciAsked = function() isTRUE(self$options$coef_ci),
    .limitsAsked = function() isTRUE(self$options$coef_ci) || isTRUE(self$options$coef_se),
    .limitsWhat = function() if (isTRUE(self$options$coef_ci)) "confidence intervals" else "standard errors",
    .capitalize = function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2)),

    .slopeIntercept = function() {
      identical(as.character(self$options$parameterization), "slopeint") &&
        !(private$.type() %in% private$.oneForm)
    },

    .oneForm = c("ideal", "ggum", "ULL", "grsm", "rsm", "gum"),

    .mirtType = function() {
      type <- private$.type()
      if (identical(type, "gpcmIRT") && private$.slopeIntercept()) "gpcm" else private$.mirtTypeOf(type)
    },

    .useIRTpars = function() {
      !(private$.type() %in% private$.oneForm) && !private$.slopeIntercept()
    },

    .logisticColumns = function(itemtype, slope) {
      intercept <- if (slope) "d" else "b"
      first     <- if (slope) "a1" else "a"
      raw <- switch(itemtype,
        Rasch  = if (private$.commonSlope("Rasch")) c(first, intercept) else intercept,
        `2PL`  = c(first, intercept),
        `3PL`  = c(first, intercept, "g"),
        `3PLu` = c(first, intercept, "u"),
        `4PL`  = c(first, intercept, "g", "u"),
        `5PL`  = c(first, intercept, "g", "u", if (slope) "logS" else "S"))
      shown <- if (slope)
        c(a1 = "a", d = "d", g = "g", u = "u", logS = "ln(e)")[raw]
      else
        c(a = "a", b = "b", g = "c", u = "d", S = "e")[raw]
      list(raw = raw, shown = unname(shown))
    },

    .ciCoefsSingle = function(model, level) {
      cl <- tryCatch(
        mirt::coef(model, simplify = FALSE, IRTpars = private$.useIRTpars(),
                   CI = level / 100),
        error = function(e) NULL)
      if (is.null(cl))
        return(NULL)
      cl[setdiff(names(cl), "GroupPars")]
    },

    .seCoefsSingle = function(model) {
      cl <- tryCatch(
        mirt::coef(model, simplify = FALSE, IRTpars = private$.useIRTpars(), printSE = TRUE),
        error = function(e) NULL)
      if (is.null(cl))
        return(NULL)
      cl[setdiff(names(cl), "GroupPars")]
    },

    .hasCILimitsSingle = function(model) {
      items <- private$.ciCoefs(model, 95)
      if (is.null(items))
        return(FALSE)
      any(vapply(items, function(x) {
        is.matrix(x) && nrow(x) == 3 && any(!is.na(x[2:3, ]))
      }, TRUE))
    },

    .fitSEModelSingle = function(fitted_model) {
      args <- list(model = private$.mirtModel(),
                   itemtype = private$.mirtType(),
                   method = self$options$estimator,
                   dentype = private$.dentype(),
                   calcNull = FALSE,
                   verbose = FALSE,
                   technical = private$.technical())
      args <- c(args, private$.mirtKey())
      se_args <- list(SE = TRUE, SE.type = self$options$se_type)
      fit <- function(...) {
        tryCatch(suppressWarnings(suppressMessages(
          do.call(mirt::mirt, c(list(private$.modelData()), args, list(...))))),
          error = function(e) NULL)
      }

      common <- private$.commonSlope(private$.mirtType())
      if (!private$.dentype() %in% c("EH", "EHW")) {
        start <- mirt::mod2values(fitted_model)
        cs <- if (common) private$.commonSlopeArgs(start) else NULL
        se_model <- do.call(fit, c(list(pars = start, TOL = NaN), se_args, if (!is.null(cs)) list(constrain = cs$constrain)))
        if (!is.null(se_model))
          return(if (private$.hasCILimits(se_model)) private$.slimModel(se_model) else NULL)
      }

      fixed <- private$.fixedPars()
      held <- private$.latentPars(fixed$pars)
      if (common) {
        if (is.null(held)) held <- tryCatch(suppressWarnings(suppressMessages(do.call(mirt::mirt, c(list(private$.modelData()), args, list(pars = "values"))))),
                                            error = function(e) NULL)
        cs <- private$.commonSlopeArgs(held)
        if (!is.null(cs)) { held <- cs$pars; se_args$constrain <- cs$constrain }
      }
      se_model <- do.call(fit, c(se_args, if (!is.null(held)) list(pars = held)))
      if (!is.null(se_model) && private$.hasCILimits(se_model))
        private$.slimModel(se_model)
      else
        NULL
    },

    .slimModel = function(model) {
      slim <- tryCatch({
        m <- model
        m@Internals <- model@Internals[intersect(names(model@Internals), "shortpars")]
        if (identical(private$.ciCoefs(m, 95), private$.ciCoefs(model, 95))) m else model
      }, error = function(e) model)
      slim
    },

    .getSEModel = function(fitted_model) {
      holder <- private$.seHolder()
      cached <- holder$state
      if (!is.null(cached))
        return(cached)

      se_model <- private$.fitSEModel(fitted_model)
      value <- list(status = if (is.null(se_model)) "unavailable" else "ok",
                    model = se_model)
      holder$setState(value)
      value
    },

    .ciText = function(lower, upper) {
      paste0("(", private$.fmtNumber(lower), " - ", private$.fmtNumber(upper), ")")
    },

    .coefCIRowKey = function(item) paste0("ci|", item),

    .textWidth = function(x) {
      width <- c("." = 0.27, "(" = 0.32, ")" = 0.32, " " = 0.27, "-" = 0.31,
                 "\u2212" = 0.56, "\u00a0" = 0.27)
      chars <- strsplit(x, "")[[1]]
      sum(ifelse(chars %in% names(width), width[chars], 0.55))
    },

    .centredEstimate = function(estimate, limits_text, marked = FALSE) {
      text <- private$.fmtNumber(estimate)
      pad  <- (private$.textWidth(limits_text) - private$.textWidth(text)) / 2
      paste0(if (marked) private$.italic(text) else text, strrep("\u00a0", max(0, round(pad / 0.27))))
    },

    .italic = function(text) paste0("<i>", text, "</i>"),

    .smallNumber = function(x) length(x) == 1 && is.numeric(x) && is.finite(x) && x != 0 && abs(x) < 0.001,

    .fmtSmall = function(x) if (x > 0) "< .001" else "> \u2212.001",

    .fmtNumber = function(x) {
      if (is.character(x))
        return(x)
      if (private$.smallNumber(x))
        return(private$.fmtSmall(x))
      gsub("-", "\u2212", formatC(x, format = "f", digits = 3), fixed = TRUE)
    },

    .fmtBounded = function(x) {
      if (length(x) != 1 || !is.finite(x))
        return(x)
      if (private$.smallNumber(x))
        return(private$.fmtSmall(x))
      text <- formatC(x, format = "f", digits = 3)
      if (abs(x) < 1)
        text <- sub("^(-?)0\\.", "\\1.", text)
      gsub("-", "\u2212", text, fixed = TRUE)
    },

    .unitColumns = c("p", "TLI", "CFI", "RMSEA", "RMSEA_5", "RMSEA_95", "SRMSR", "rmsea"),

    .signedColumns = c("lambda"),

    .tidyValues = function(values) {
      for (name in names(values)) {
        value <- values[[name]]
        if (!is.numeric(value) || length(value) != 1 || !is.finite(value))
          next
        if (name %in% private$.signedColumns)
          values[[name]] <- private$.fmtBounded(value)
        else if (name %in% private$.unitColumns) {
          if (value < 0) values[[name]] <- private$.fmtBounded(value)
        } else if (private$.smallNumber(value))
          values[[name]] <- private$.fmtNumber(value)
      }
      values
    },

    .tidyTables = function() {
      tidy <- function(table) {
        if (!isTRUE(table$visible) || is.null(table$rowCount) || table$rowCount == 0L)
          return()
        for (column in table$columns) {
          if (!identical(column$type, "number") || !isTRUE(column$visible) || grepl("pvalue", column$format, fixed = TRUE))
            next
          for (i in seq_len(table$rowCount)) {
            value <- table$getCell(rowNo = i, col = column$name)$value
            if (private$.smallNumber(value))
              table$setCell(rowNo = i, col = column$name, value = private$.fmtSmall(value))
          }
        }
      }
      walk <- function(node) {
        if (inherits(node, "Table"))
          tidy(node)
        else if (inherits(node, "Group") || inherits(node, "Array"))
          for (child in node$items) walk(child)
      }
      walk(self$results)
    },

    .dropCIRowsIfModelFailed = function() {
      state <- private$.res()$modelState$state
      if (private$.itemsReady() && !is.null(state) && !identical(state$status, "ok"))
        private$.syncCoefRows(private$.asChr(self$options$items), FALSE)
    },

    .syncCoefRowsSingle = function(item_names, with_ci) {
      table <- private$.res()$Coefs
      want <- if (with_ci)
        as.vector(rbind(item_names, vapply(item_names, private$.coefCIRowKey, "")))
      else
        item_names
      if (identical(as.character(unlist(table$rowKeys)), want))
        return()
      table$deleteRows()
      for (item in item_names) {
        table$addRow(rowKey = item, values = list(item = item))
        if (with_ci)
          table$addRow(rowKey = private$.coefCIRowKey(item), values = list(item = ""))
      }
    },


    .altRank = c(Rasch = 1, `2PL` = 2, `3PL` = 3, `3PLu` = 3, `4PL` = 4, `5PL` = 5),

    .altPoly = list(graded = "grsm", gpcmIRT = c("rsm", "pcm"), ggum = "gum", pcm = "rsm", ghcm = "hcm"),

    .altBase = function() {
      type <- as.character(self$options$altitemtype)
      if (identical(type, "3PL") && identical(as.character(self$options$altasymptote), "upper"))
        type <- "3PLu"
      if (length(type) == 1 && (type %in% names(private$.altRank) || type %in% c("grsm", "rsm", "pcm", "gum", "hcm")))
        type
      else
        NA_character_
    },

    .currentBase = function() {
      variant <- private$.variant()
      if (!is.na(variant))
        return(variant)
      type <- as.character(self$options$itemtype)
      if (identical(type, "3PL") && identical(as.character(self$options$asymptote), "upper"))
        type <- "3PLu"
      type
    },

    .altNested = function() {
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

    .altProblem = function() {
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

    .altType = function() {
      type <- private$.altBase()
      if (is.na(type))
        return(NA_character_)
      if (type %in% c("grsm", "rsm", "pcm", "gum", "hcm"))
        return(private$.mirtTypeOf(type))
      if (!private$.nested())
        return(type)
      unname(private$.nestedTypes[type])
    },

    .altModel = function() {
      type <- private$.altBase()
      if (is.na(type)) 1 else private$.mirtModel(type)
    },

    .deltaBased = function() {
      based <- as.character(self$options$delta_based)
      if (length(based) == 1 && based %in% c("G2", "M2", "M2star", "C2")) based else "G2"
    },

    .compKeys = function() {
      criteria <- intersect(c("aic", "bic", "sabic", "hq"), private$.asChr(self$options$comparison))
      c("chi_sq",
        if (length(criteria) > 0) paste0("delta_", criteria),
        paste0("delta_", c("rmsea", "cfi", "tli", if (private$.deltaBased() != "G2") "srmsr")))
    },

    .compLabels = c(chi_sq = "χ²", delta_aic = "ΔAIC", delta_bic = "ΔBIC", delta_sabic = "ΔSABIC",
                    delta_hq = "ΔHQ", delta_rmsea = "ΔRMSEA", delta_cfi = "ΔCFI",
                    delta_tli = "ΔTLI", delta_srmsr = "ΔSRMSR"),

    .getComparison = function(fitted_model) {
      holder <- private$.res()$comparisonState
      cached <- holder$state
      if (!is.null(cached))
        return(cached)

      value <- list(status = "failed", anova = NULL)

      alt_type  <- private$.altType()
      alt_model <- if (is.null(private$.knownThetaVar()) && private$.altNested() && !is.na(alt_type))
        private$.fitModel(alt_type, model = private$.altModel()) else NULL
      if (!is.null(alt_model)) {
        alt_converged <- tryCatch({
          mirt::extract.mirt(alt_model, "converged")
        }, error = function(e) {
          TRUE
        })
        if (alt_converged) {
          anova_result <- tryCatch({
            anova(alt_model, fitted_model)
          }, error = function(e) {
            NULL
          })
          if (!is.null(anova_result) && all(is.finite(c(anova_result$AIC, anova_result$BIC))))
            value <- list(status = "ok", anova = anova_result, model = alt_model, m2 = list())
        }
      }

      holder$setState(value)
      value
    },

    .comparisonM2 = function(fitted_model, comparison, based) {
      cached <- comparison$m2[[based]]
      if (!is.null(cached))
        return(cached)
      type <- switch(based, M2 = NULL, M2star = "M2*", C2 = "C2")
      run <- function(model) {
        tryCatch(private$.m2(model, type),
                 error = function(e) sub("[[:space:]]+$", "", conditionMessage(e)))
      }
      result <- list(current = run(fitted_model), alt = run(comparison$model))
      comparison$m2[[based]] <- result
      private$.res()$comparisonState$setState(comparison)
      result
    },

    .plotModel = function() {
      state <- private$.res()$modelState$state
      if (is.null(state))
        return(NULL)
      if (!is.null(private$.plotGroup))
        return(private$.groupModel(state$model, private$.plotGroup))
      state$model
    },


    .nestedLayout = function(itemtype, slope, params) {
      key   <- private$.scoringKey()
      data  <- private$.modelData()
      cats  <- lapply(seq_len(ncol(data)), function(i) sort(unique(data[!is.na(data[, i]), i])))
      codes <- sort(unique(unlist(cats)))
      use_letters <- isTRUE(key$letters)
      subscript <- function(code) {
        if (use_letters && code >= 1 && code <= 26 && code == round(code))
          LETTERS[code]
        else
          as.character(code)
      }

      prefix <- c(a = "a_", intercept = if (slope) "d_" else "c_")
      slope_raw     <- if (slope) "ak" else "a"
      intercept_raw <- if (slope) "d"  else "c"
      first         <- if (slope) 0L   else 1L
      pattern       <- paste0("^", slope_raw, "[0-9]+$")

      by_item <- lapply(seq_along(cats), function(i) {
        correct <- key$key[i]
        wrong   <- setdiff(cats[[i]], correct)
        n <- sum(grepl(pattern, params[[i]]))
        if (length(wrong) != n)
          wrong <- seq_len(n)
        j <- first + seq_along(wrong) - 1L
        list(correct = as.character(correct),
             a = stats::setNames(c(if (slope) "a1" else "a", paste0(slope_raw, j)),
                                 as.character(c(correct, wrong))),
             intercept = stats::setNames(c(if (slope) "d" else "b", paste0(intercept_raw, j)),
                                         as.character(c(correct, wrong))))
      })

      col_names  <- c(paste0(prefix[["a"]], codes), paste0(prefix[["intercept"]], codes))
      col_titles <- c(sprintf("a<sub>%s</sub>", vapply(codes, subscript, "")),
                  sprintf("%s<sub>%s</sub>", if (slope) "d" else "c", vapply(codes, subscript, "")))

      asymptotes <- c(g = if (slope) "g" else "c", u = if (slope) "u" else "d")
      present <- c(g = itemtype %in% c("3PLNRM", "4PLNRM"), u = itemtype %in% c("3PLuNRM", "4PLNRM"))
      col_names  <- c(col_names, names(asymptotes)[present])
      col_titles <- c(col_titles, unname(asymptotes[present]))

      locate <- function(column) {
        if (column %in% names(asymptotes))
          return(NULL)
        list(slot = if (startsWith(column, prefix[["a"]])) "a" else "intercept",
             code = sub("^[a-z]_", "", column))
      }
      if (!isTRUE(self$options$nested_compact)) {
        first_names  <- c("lg_a", if (slope) "lg_d" else "lg_b", names(asymptotes)[present])
        first_titles <- c("a", if (slope) "d" else "b", unname(asymptotes[present]))
        return(list(
          names = c(first_names, col_names[seq_len(2L * length(codes))]),
          titles = c(first_titles, col_titles[seq_len(2L * length(codes))]),
          param = function(i, column) {
            if (column %in% names(asymptotes))
              return(if (column %in% params[[i]]) column else NA_character_)
            correct <- by_item[[i]]$correct
            if (column == "lg_a") return(unname(by_item[[i]]$a[correct]))
            if (column %in% c("lg_d", "lg_b")) return(unname(by_item[[i]]$intercept[correct]))
            what <- locate(column)
            if (identical(what$code, correct))
              return(NA_character_)
            raw <- by_item[[i]][[what$slot]][what$code]
            if (is.na(raw)) NA_character_ else unname(raw)
          },
          marked = function(i, column) FALSE))
      }
      list(
        names = col_names, titles = col_titles,
        param = function(i, column) {
          what <- locate(column)
          if (is.null(what))
            return(if (column %in% params[[i]]) column else NA_character_)
          raw <- by_item[[i]][[what$slot]][what$code]
          if (is.na(raw)) NA_character_ else unname(raw)
        },
        marked = function(i, column) {
          what <- locate(column)
          !is.null(what) && identical(what$code, by_item[[i]]$correct)
        })
    },


    .coefTitles = function(itemtype, titles, slope = FALSE) {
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

    .coefValue = function(value, param) {
      if (private$.smallNumber(value))
        private$.fmtNumber(value)
      else value
    },

    .genDifficultyWanted = function() {
      isTRUE(self$options$gen_difficulty) &&
        identical(as.character(self$options$parameterization), "discdiff") &&
        self$options$itemtype %in% c("graded", "gpcmIRT", "nominal")
    },
    .idealLocationWanted = function() {
      isTRUE(self$options$ideal_location) &&
        (identical(self$options$itemtype, "ideal") ||
           (identical(self$options$itemtype, "ghcm") && private$.slopeIntercept()))
    },

    .fillCoefsFromCache = function() {
      state <- private$.res()$modelState$state
      if (private$.itemsReady() && !is.null(state) && identical(state$status, "ok"))
        private$.fillCoefs(state$model)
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
      table$setNote("scored", NULL)
      table$setNote("variant", NULL)
      table$setNote("envelope", if (private$.ciWanted() && private$.noEnvelope())
        paste0("The plots have no confidence envelopes for this model: mirt takes too long to compute them."))
      table$setNote("unipolar", NULL)

      ci_items <- NULL
      ci_rows  <- FALSE
      final    <- TRUE
      show_se <- private$.seWanted()
      if (private$.limitsWanted()) {
        se_state <- if (compute) private$.getSEModel(mg) else
          private$.seHolder()$state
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


    .fillLoadingsFromCache = function() {
      state <- private$.res()$modelState$state
      if (private$.itemsReady() && !is.null(state) && identical(state$status, "ok"))
        private$.fillLoadings(state$model)
    },

    .fillLoadingsSingle = function(fitted_model) {
      table <- private$.res()$Loadings
      items <- private$.asChr(self$options$items)

      if (!isTRUE(self$options$std_loadings) || isTRUE(table$state$failed) ||
          length(items) == 0)
        return()

      pending <- vapply(items, function(item) private$.needsValue(table, item, "lambda"),
                        logical(1))
      if (!any(pending))
        return()

      loadings <- tryCatch({
        rot <- mirt::summary(fitted_model, verbose = FALSE)$rotF
        values <- as.numeric(rot[, 1])
        names(values) <- rownames(rot)
        if (length(values) != length(items) || any(!is.finite(values)))
          stop("unexpected loadings")
        if (all(items %in% names(values)))
          values <- values[items]
        else
          names(values) <- items
        values
      }, error = function(e) NULL)

      if (is.null(loadings)) {
        table$setState(list(failed = TRUE))
        private$.refreshDisplay()
        return()
      }

      for (item in items)
        table$setRow(rowKey = item, values = private$.tidyValues(
          list(item = item, lambda = unname(loadings[item]))))
    },


    .fillModelFit = function(fitted_model) {
      table    <- private$.res()$ModelFit
      selected <- private$.asChr(self$options$fit)

      m2_values <- function(m) {
        limit <- function(x) if (is.null(x) || length(x) != 1) NA_real_ else x
        list(Value = m$M2, df = m$df, p = m$p,
             TLI = m$TLI, CFI = m$CFI, RMSEA = m$RMSEA,
             RMSEA_5 = limit(m$RMSEA_5), RMSEA_95 = limit(m$RMSEA_95),
             SRMSR = private$.srmsr(m))
      }

      one <- function(x) if (is.null(x) || length(x) != 1) NA_real_ else suppressWarnings(as.numeric(x))
      g2_usable <- is.finite(one(fitted_model@Fit$G2)) && is.finite(one(fitted_model@Fit$df)) && one(fitted_model@Fit$df) < 1e9
      g2_missing <- if ("G2" %in% selected && is.null(private$.knownThetaVar()) && !g2_usable)
        "G\u00b2: there are too many possible response patterns for it to be computed"
      if ("G2" %in% selected && is.null(private$.knownThetaVar()) && g2_usable &&
          private$.needsValue(table, "G2", "Value")) {
        table$setRow(rowKey = "G2", values = private$.tidyValues(list(
          Index = "G²",
          Value = fitted_model@Fit$G2,
          df = fitted_model@Fit$df,
          p = fitted_model@Fit$p,
          TLI = fitted_model@Fit$TLI,
          CFI = fitted_model@Fit$CFI,
          RMSEA = fitted_model@Fit$RMSEA
        )))
      }

      not_computed <- if (is.null(g2_missing)) character() else g2_missing
      for (stat in list(list("M2", "M\u2082", NULL), list("M2star", "M\u2082*", "M2*"),
                        list("C2", "C\u2082", "C2"))) {
        if (!(stat[[1]] %in% selected) || !private$.needsValue(table, stat[[1]], "Value"))
          next
        m2 <- tryCatch(private$.m2(fitted_model, stat[[3]]), error = function(e) e)
        if (inherits(m2, "error")) {
          not_computed <- c(not_computed, sprintf("%s: %s", stat[[2]],
                                                  sub("[[:space:]]+$", "", conditionMessage(m2))))
          next
        }
        table$setRow(rowKey = stat[[1]], values = private$.tidyValues(
          c(list(Index = stat[[2]]), m2_values(m2))))
      }
      table$setNote("notcomputed", if (length(not_computed) > 0)
        paste0("Not computed (mirt): ", paste(not_computed, collapse = "; "), "."))
    },

    .m2 = function(fitted_model, type = NULL) {
      args <- c(list(fitted_model, na.rm = TRUE),
                if (!is.null(type)) list(type = type),
                private$.densityArgs())
      do.call(mirt::M2, args)
    },


    .computeItemFit = function(fitted_model, mirt_stat) {
      if (private$.nested() && mirt_stat %in% private$.nestedNoFit)
        stop("not available for nested logistic models")
      complete <- mirt_stat %in% c("S_X2", "Zh")
      adjust   <- private$.pAdjust(self$options$fit_adjust)
      chosen   <- if (private$.fitItemsChosen()) private$.fitIndices() else NULL
      one_call <- function(which, p.adjust) {
        args <- c(list(fitted_model, fit_stats = mirt_stat, na.rm = complete, p.adjust = p.adjust),
                  if (!is.null(which)) list(which.items = which),
                  private$.densityArgs())
        do.call("itemfit", args)
      }
      compute <- function() {
        all_items <- tryCatch(one_call(chosen, adjust), error = function(e) e)
        if (!inherits(all_items, "error"))
          return(all_items)
        index  <- if (is.null(chosen)) seq_len(ncol(mirt::extract.mirt(fitted_model, "data"))) else chosen
        pieces <- lapply(index, function(i) tryCatch(one_call(i, "none"), error = function(e) NULL))
        done   <- !vapply(pieces, is.null, TRUE)
        if (!any(done))
          stop(all_items)
        out <- do.call(rbind, lapply(pieces[done], as.data.frame))
        rownames(out) <- NULL
        for (p in intersect(c("p.X2", "p.G2", "p.S_X2", "p.PV_Q1"), names(out)))
          out[[p]] <- stats::p.adjust(out[[p]], method = adjust)
        if (any(!done))
          attr(out, "missing_items") <- private$.asChr(self$options$items)[index[!done]]
        out
      }
      if (identical(mirt_stat, "PV_Q1"))
        private$.withFixedSeed(compute())
      else
        compute()
    },

    .seedValue = function() {
      seed <- suppressWarnings(as.integer(self$options$seed))
      if (length(seed) != 1 || is.na(seed))
        seed <- 172L
      seed
    },

    .withFixedSeed = function(expr, seed = private$.seedValue()) {
      env <- globalenv()
      had_seed <- exists(".Random.seed", envir = env, inherits = FALSE)
      if (had_seed)
        old_seed <- get(".Random.seed", envir = env, inherits = FALSE)
      on.exit({
        if (had_seed)
          assign(".Random.seed", old_seed, envir = env)
        else if (exists(".Random.seed", envir = env, inherits = FALSE))
          rm(".Random.seed", envir = env)
      }, add = TRUE)
      set.seed(seed)
      expr
    },

    .itemFitRowItems = function(fit_stats, items) {
      if (!is.null(fit_stats$item)) {
        rows <- as.character(fit_stats$item)
      } else {
        index <- suppressWarnings(as.numeric(rownames(fit_stats)))
        if (anyNA(index) || any(index < 1 | index > length(items)))
          return(NULL)
        rows <- items[index]
      }
      if (anyNA(rows) || !all(rows %in% items))
        return(NULL)
      rows
    },

    .fillItemFitOne = function(fitted_model, compute = TRUE) {
      table <- private$.res()$ItemFit
      stats <- private$.itemFitDisplayStats()
      items <- private$.fitItemNames()
      all_items <- private$.asChr(self$options$items)

      if (length(stats) == 0)
        return()

      failed  <- private$.itemFitFailed()
      state   <- private$.res()$ItemFit$state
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


    .pAdjustNames = c(none = "none", holm = "Holm", hochberg = "Hochberg", hommel = "Hommel",
                      bonferroni = "Bonferroni"),

    .pAdjust = function(value) {
      value <- as.character(value)
      if (length(value) == 1 && value %in% names(private$.pAdjustNames)) value else "none"
    },


    .ldTests = list(
      list(option = "ld_chisq", type = "LD",   table = "LDChi", label = "χ²"),
      list(option = "ld_g2",    type = "LDG2", table = "LDG2",  label = "G²")),

    .ldQ3 = function() identical(as.character(self$options$ld_corr), "q3"),

    .ldAny = function() isTRUE(self$options$ld_chisq) || isTRUE(self$options$ld_g2),

    .ldHideLimit = function() {
      if (!isTRUE(self$options$ld_hide))
        return(NULL)
      limit <- suppressWarnings(as.numeric(self$options$ld_hide_value))
      if (length(limit) != 1 || !is.finite(limit) || limit < 0)
        return(NULL)
      limit
    },

    .ldRowKeys = function(item) paste0(item, c("|stat", "|df", "|p")),

    .ldTestNote = function() NULL,
    .ldTestNoteText = function() {
      adjust <- private$.pAdjust(self$options$ld_adjust)
      paste0("Statistic, degrees of freedom and p-value of the test for each pair of items (below the diagonal)",
             if (adjust == "none") "" else sprintf("; the p-values are corrected with the %s method", private$.pAdjustNames[[adjust]]),
             ".")
    },

    .ldCorrSource = function() {
      if (private$.ldQ3()) "q3" else if (isTRUE(self$options$ld_chisq)) "chi" else "g2"
    },

    .ldCorrNote = function(source = private$.ldCorrSource()) NULL,
    .ldCorrNoteText = function(source = private$.ldCorrSource()) {
      limit <- private$.ldHideLimit()
      paste0(
        switch(source,
               q3  = "Residual correlations Q₃ (below the diagonal).",
               chi = "Signed Cramér's V of the residuals of the χ² test (below the diagonal).",
               g2  = "Signed Cramér's V of the residuals of the G² test (below the diagonal)."),
        if (!is.null(limit))
          sprintf(" Residual correlations smaller than +/-%s are hidden.", format(limit)) else "")
    },

    .fmtP = function(p) {
      if (is.na(p)) "" else if (p < 0.001) "< .001"
      else sub("^0\\.", ".", formatC(p, format = "f", digits = 3))
    },

    .fillLocalDependenceOne = function(fitted_model) {
      items <- private$.asChr(self$options$items)
      n <- length(items)

      for (test in private$.ldTests) {
        table <- private$.res()[[test$table]]
        if (!isTRUE(self$options[[test$option]]) || isTRUE(table$state$done))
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

    .fillLDCorrelations = function(items, fitted_model) {
      if (!private$.ldAny())
        return()
      table <- private$.res()$LDCorr
      n <- length(items)
      state <- table$state

      if (is.null(state) || !isTRUE(state$done)) {
        state <- list(done = TRUE, source = private$.ldCorrSource())
        if (identical(state$source, "q3")) {
          q3 <- tryCatch(suppressWarnings(suppressMessages(
            do.call(mirt::residuals, c(list(fitted_model, type = "Q3", verbose = FALSE),
                                       private$.densityArgs())))),
            error = function(e) e)
          if (inherits(q3, "error") || !is.matrix(q3) || nrow(q3) != n || ncol(q3) != n) {
            message <- if (inherits(q3, "error")) sub("[[:space:]]+$", "", conditionMessage(q3)) else "unexpected result"
            state$q3 <- sprintf("Q₃ could not be computed (mirt: %s); the signed Cramér's V is shown instead.", message)
            state$source <- if (isTRUE(self$options$ld_chisq)) "chi" else "g2"
          } else {
            state$matrix <- unclass(q3)
          }
        }
        if (is.null(state$matrix)) {
          from <- private$.res()[[if (identical(state$source, "chi")) "LDChi" else "LDG2"]]$state
          if (!is.null(from$cramer))
            state$matrix <- from$cramer
          else
            state$failed <- "The residual correlations could not be computed (the test failed)."
        }
        table$setState(state)
      }
      if (is.null(state$matrix))
        return()

      hide <- private$.ldHideLimit()
      for (i in seq_len(n)) {
        values <- list(row = items[i])
        for (j in seq_len(n)) {
          values[[paste0("v", j)]] <- if (i == j) "—"
            else if (i > j) {
              v <- state$matrix[i, j]
              if (is.na(v) || (!is.null(hide) && abs(v) < hide)) "" else private$.fmtBounded(v)
            }
            else ""
        }
        table$setRow(rowKey = items[i], values = values)
      }
    },


    .fillAreaInfoSingle = function(fitted_model) {
      table  <- private$.res()$AreaInfo
      bounds <- private$.areaBounds()

      if (!isTRUE(self$options$areainfo) || is.null(bounds) || private$.unipolar() ||
          isTRUE(table$state$failed))
        return()

      if (!private$.needsValue(table, "Selected", "area"))
        return()

      ok <- tryCatch({
        area_info <- mirt::areainfo(fitted_model, theta_lim = bounds)

        table$setRow(rowKey = "Selected", values = private$.tidyValues(
          list(row = "Selected", area = area_info$Info)))
        table$setRow(rowKey = "Total", values = private$.tidyValues(
          list(row = "Total", area = area_info$TotalInfo)))
        table$setRow(rowKey = "Proportion", values = private$.tidyValues(
          list(row = "%", area = area_info$Proportion * 100)))
        TRUE
      }, error = function(e) {
        FALSE
      })

      if (!ok)
        table$setState(list(failed = TRUE))
    },


    .fillModelComparison = function(fitted_model) {
      if (identical(as.character(self$options$altitemtype), "none"))
        return()
      if (!private$.altNested()) {
        if (length(private$.res()$ModelComparison$rowKeys) > 0)
          private$.res()$ModelComparison$deleteRows()
        return()
      }

      table <- private$.res()$ModelComparison
      keys  <- private$.compKeys()
      missing_keys <- keys[vapply(keys, function(key) {
        private$.needsValue(table, key, "Value")
      }, logical(1))]

      if (length(missing_keys) == 0)
        return()

      comparison <- private$.getComparison(fitted_model)
      if (!identical(comparison$status, "ok"))
        return()

      anova_result <- comparison$anova
      labels <- private$.compLabels

      if ("chi_sq" %in% missing_keys) {
        table$setRow(rowKey = "chi_sq", values = private$.tidyValues(list(
          Index = labels[["chi_sq"]],
          Value = anova_result$X2[2],
          df = anova_result$df[2],
          p = anova_result$p[2]
        )))
      }

      for (index in c("aic", "bic", "sabic", "hq")) {
        key <- paste0("delta_", index)
        if (key %in% missing_keys) {
          values <- anova_result[[toupper(index)]]
          table$setRow(rowKey = key, values = private$.tidyValues(list(
            Index = labels[[key]], Value = values[1] - values[2], df = "", p = "")))
        }
      }

      fit_keys <- intersect(missing_keys, c("delta_rmsea", "delta_cfi", "delta_tli", "delta_srmsr"))
      if (length(fit_keys) > 0) {
        based <- private$.deltaBased()
        problem <- NULL
        if (based == "G2") {
          current <- as.list(fitted_model@Fit)
          alt     <- as.list(comparison$model@Fit)
        } else {
          m2 <- private$.comparisonM2(fitted_model, comparison, based)
          label <- unname(private$.fitLabels[based])
          if (is.character(m2$current) || is.character(m2$alt)) {
            problem <- sprintf("The differences could not be computed with %s (mirt: %s).", label,
                               if (is.character(m2$current)) m2$current else m2$alt)
          } else {
            current <- as.list(m2$current)
            alt     <- as.list(m2$alt)
          }
        }
        for (key in fit_keys) {
          index <- toupper(sub("^delta_", "", key))
          value <- if (is.null(problem)) {
            d <- suppressWarnings(as.numeric(alt[[index]]) - as.numeric(current[[index]]))
            if (length(d) == 1 && is.finite(d)) d else NA_real_
          } else NA_real_
          table$setRow(rowKey = key, values = private$.tidyValues(
            list(Index = labels[[key]], Value = value, df = "", p = "")))
        }
        table$setNote("deltafail", problem)
      }
    },


    .relFitLabels = c(aic = "AIC", bic = "BIC", sabic = "SABIC", hq = "HQ"),

    .relFitSelected = function() {
      intersect(names(private$.relFitLabels), private$.asChr(self$options$relfit))
    },

    .fillRelativeFit = function(fitted_model) {
      table <- private$.res()$RelativeFit
      if (!is.null(private$.knownThetaVar()))
        return()
      for (key in private$.relFitSelected()) {
        if (!private$.needsValue(table, key, "Value"))
          next
        name  <- private$.relFitLabels[[key]]
        value <- suppressWarnings(as.numeric(fitted_model@Fit[[name]]))
        table$setRow(rowKey = key, values = private$.tidyValues(list(
          Index = name,
          Value = if (length(value) == 1 && is.finite(value)) value else NA_real_)))
      }
    },


    .nnBase = function() {
      type <- as.character(self$options$nn_itemtype)
      if (identical(type, "3PL") && identical(as.character(self$options$nn_asymptote), "upper"))
        type <- "3PLu"
      if (length(type) != 1 || identical(type, "none") || is.na(type)) NA_character_ else type
    },

    .nnModel = function() 1,

    .nnType = function() {
      type <- private$.nnBase()
      if (is.na(type))
        return(NA_character_)
      if (grepl("NRM$", type))
        return(type)
      if (private$.nested())
        return(unname(private$.nestedTypes[type]))
      if (identical(type, "gpcmIRT") && private$.slopeIntercept())
        return("gpcm")
      type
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

    .nnSETypes = function() {
      chosen <- as.character(self$options$se_type)
      unique(c("Oakes", setdiff(chosen, c("sandwich", "crossprod"))))
    },

    .seModelFor = function(model, itemtype, fixed = NULL, syntax = 1) {
      args <- c(list(model = syntax, itemtype = itemtype, method = self$options$estimator,
                     dentype = private$.dentype(), calcNull = FALSE, verbose = FALSE,
                     technical = private$.technical()),
                private$.keyFor(itemtype))
      has_vcov <- function(m) {
        v <- tryCatch(mirt::extract.mirt(m, "vcov"), error = function(e) NULL)
        is.matrix(v) && !(length(v) == 1 && is.na(v[1, 1]))
      }
      fit <- function(...) {
        tryCatch(suppressWarnings(suppressMessages(
          do.call(mirt::mirt, c(list(private$.modelData()), args, list(...))))),
          error = function(e) NULL)
      }
      if (private$.commonSlope(itemtype, syntax)) {
        cs <- private$.commonSlopeArgs(mirt::mod2values(model))
        if (!is.null(cs)) args$constrain <- cs$constrain
        if (!is.null(fixed)) fixed <- private$.commonSlopeArgs(fixed)$pars
        else fixed <- cs$pars
      }
      for (type in private$.nnSETypes()) {
        if (!private$.dentype() %in% c("EH", "EHW")) {
          m <- fit(pars = mirt::mod2values(model), TOL = NaN, SE = TRUE, SE.type = type)
          if (!is.null(m) && has_vcov(m))
            return(m)
        }
        m <- do.call(fit, c(list(SE = TRUE, SE.type = type), if (!is.null(fixed)) list(pars = fixed)))
        if (!is.null(m) && has_vcov(m))
          return(m)
      }
      NULL
    },

    .rhoLabel = "\u03c1\u0302",

    .rhoHat = function(model1, model2) {
      d <- tryCatch(nonnest2::llcont(model1) - nonnest2::llcont(model2), error = function(e) NULL)
      d <- d[is.finite(d)]
      if (length(d) == 0)
        return(NA_real_)
      exp(mean(d))
    },

    .getNonNested = function(fitted_model) {
      holder <- private$.res()$nonNestedState
      cached <- holder$state
      if (!is.null(cached))
        return(cached)

      value <- list(status = "failed", failed = TRUE,
                    problem = "The tests could not be computed for the selected models.")
      alt_type <- private$.nnType()
      alt_fit  <- private$.fitModel(alt_type, model = private$.nnModel())
      alt_ok   <- !is.null(alt_fit) && isTRUE(tryCatch(mirt::extract.mirt(alt_fit, "converged"), error = function(e) TRUE))
      if (!alt_ok) {
        value$problem <- "The alternative model did not converge or could not be estimated."
      } else {
        current_se <- private$.seModelFor(fitted_model, private$.mirtType(), private$.fixedPars()$pars,
                                          syntax = private$.mirtModel())
        alt_se     <- private$.seModelFor(alt_fit, alt_type, syntax = private$.nnModel())
        if (is.null(current_se) || is.null(alt_se)) {
          value$problem <- if (is.null(current_se) && is.null(alt_se))
            paste0("The standard errors of the parameters, which the tests need, could not be computed for both models.")
          else
            sprintf("The standard errors of the parameters of the %s model, which the tests need, could not be computed (mirt could not invert its information matrix).",
                    if (is.null(alt_se)) "alternative" else "current")
        } else {
          result <- tryCatch(suppressWarnings(suppressMessages(
            nonnest2::vuongtest(current_se, alt_se))), error = function(e) e)
          if (inherits(result, "error")) {
            value$problem <- if (grepl("Scores computations currently not supported", conditionMessage(result), fixed = TRUE))
              paste0("The tests could not be computed: they need the scores of the persons (the derivatives of the ",
                     "log-likelihood), which mirt cannot compute for nested logistic models.")
            else
              sprintf("The tests could not be computed (%s).", sub("[[:space:]]+$", "", conditionMessage(result)))
          } else {
            value <- list(status = "ok", problem = NULL, failed = FALSE,
                          omega = result$omega, p_omega = result$p_omega, lrt = result$LRTstat,
                          p_a = result$p_LRT$A, p_b = result$p_LRT$B,
                          rho = private$.rhoHat(current_se, alt_se))
          }
        }
      }
      holder$setState(value)
      value
    },

    .fillNonNested = function(fitted_model) {
      if (is.na(private$.nnBase()) || !is.null(private$.nnProblem()))
        return()
      table <- private$.res()$NonNestedComparison
      keys <- c("omega", "lrt_a", "lrt_b", "rho")
      if (!any(vapply(keys, function(key) private$.needsValue(table, key, "Value"), logical(1))))
        return()

      result <- private$.getNonNested(fitted_model)
      if (!identical(result$status, "ok")) {
        table$setNote("problem", result$problem)
        return()
      }
      table$setRow(rowKey = "omega", values = list(Statistic = "ω²", Value = result$omega, p = result$p_omega))
      table$setRow(rowKey = "lrt_a", values = list(Statistic = "LRT", Value = result$lrt, p = result$p_a))
      table$setRow(rowKey = "lrt_b", values = list(Statistic = "LRT", Value = result$lrt, p = result$p_b))
      table$setRow(rowKey = "rho",   values = list(Statistic = private$.rhoLabel, Value = result$rho, p = NA_real_))
    },


    .scoreMethods = c("EAP", "MAP", "ML", "WML", "EAPsum"),

    .modelNames = c(
      Rasch    = "1-parameter logistic model",
      `2PL`    = "2-parameter logistic model",
      `3PL`    = "3-parameter logistic model",
      `3PLu`   = "3-parameter logistic model with an upper asymptote",
      `4PL`    = "4-parameter logistic model",
      `2PLNRM`  = "2-parameter nested logistic model",
      `3PLNRM`  = "3-parameter nested logistic model",
      `3PLuNRM` = "3-parameter nested logistic model with an upper asymptote",
      `4PLNRM`  = "4-parameter nested logistic model",
      `5PL`    = "asymmetric logistic model",
      graded   = "graded response model",
      gpcmIRT  = "generalized partial credit model",
      nominal  = "nominal response model",
      ideal    = "ideal point model",
      ggum     = "generalized graded unfolding model",
      ghcm     = "generalized hyperbolic cosine model",
      hcm      = "hyperbolic cosine model",
      ULL      = "unipolar log-logistic model",
      grsm     = "modified graded response model",
      rsm      = "rating scale model",
      pcm      = "partial credit model",
      gum      = "graded unfolding model"
    ),

    .modelTitles = c(
      Rasch    = "1-Parameter Logistic Model",
      `2PL`    = "2-Parameter Logistic Model",
      `3PL`    = "3-Parameter Logistic Model",
      `3PLu`   = "3-Parameter Logistic Model (Upper Asymptote)",
      `4PL`    = "4-Parameter Logistic Model",
      `1PLNRM`  = "1-Parameter Nested Logistic Model",
      `2PLNRM`  = "2-Parameter Nested Logistic Model",
      `3PLNRM`  = "3-Parameter Nested Logistic Model",
      `3PLuNRM` = "3-Parameter Nested Logistic Model (Upper Asymptote)",
      `4PLNRM`  = "4-Parameter Nested Logistic Model",
      `5PL`    = "Asymmetric Logistic Model",
      graded   = "Graded Response Model",
      gpcmIRT  = "Generalized Partial Credit Model",
      nominal  = "Nominal Response Model",
      ideal    = "Ideal Point Model",
      ggum     = "Generalized Graded Unfolding Model",
      ghcm     = "Generalized Hyperbolic Cosine Model",
      hcm      = "Hyperbolic Cosine Model",
      ULL      = "Unipolar Log-Logistic Model",
      grsm     = "Modified Graded Response Model",
      rsm      = "Rating Scale Model",
      pcm      = "Partial Credit Model",
      gum      = "Graded Unfolding Model"
    ),

    .factorScoreMethod = function() {
      method <- as.character(self$options$fscores_method)
      if (length(method) == 1 && method %in% private$.scoreMethods) method else "EAP"
    },

    .saveScoreMethod = function() {
      method <- as.character(self$options$save_fscores_method)
      if (length(method) == 1 && method %in% private$.scoreMethods) method else NULL
    },

    .thetaMethod = function() {
      method <- private$.saveScoreMethod()
      if (isTRUE(self$options$factor_scores) && !is.null(method)) method else "EAP"
    },

    .modelName = function() {
      name <- unname(private$.modelNames[private$.type()])
      if (length(name) != 1 || is.na(name))
        name <- "the selected model"
      if (private$.parsEntered())
        name <- paste(name, if (private$.parsCalibrated()) "with calibrated item parameters"
                            else "with pre-calibrated item parameters")
      name
    },



    .blCutoff = function(name = "bl_cutoff") {
      x <- private$.ggOption(name)
      x <- if (is.null(x) || !length(x)) "" else trimws(as.character(x)[1])
      if (!nzchar(x)) return(NULL)
      v <- suppressWarnings(as.numeric(gsub(",", ".", x)))
      if (length(v) == 1 && is.finite(v)) v else NA_real_
    },

    .blLevel = function() { level <- private$.ciLevel(); if (is.null(level)) 95 else level },

    .blRows = function(model) {
      missing <- model@Data$completely_missing
      n <- nrow(model@Data$data) + length(missing)
      setdiff(seq_len(n), missing)
    },

    .blScores = function(model) {
      data <- as.matrix(model@Data$data)
      storage.mode(data) <- "numeric"
      if (!private$.nested()) return(data)
      key <- private$.mirtKey()$key
      if (is.null(key)) return(NULL)
      (data == matrix(key, nrow(data), ncol(data), byrow = TRUE)) * 1
    },

    .blExpectedItem = function(model, j, theta) {
      if (private$.nested()) return(as.numeric(private$.correctProb(model, j, as.numeric(theta))[, 1]))
      Theta <- if (is.matrix(theta)) theta else matrix(theta, ncol = 1)
      as.numeric(mirt::expected.item(mirt::extract.item(model, j), Theta, min = model@Data$mins[j]))
    },

    .blCompute = function(model, items = seq_len(ncol(model@Data$data))) {
      S <- private$.blScores(model)
      if (is.null(S)) return(NULL)
      S <- S[, items, drop = FALSE]
      answered <- !is.na(S)
      some <- rowSums(answered) > 0
      X <- rowSums(S, na.rm = TRUE)
      X[!some] <- NA_real_
      z <- stats::qnorm(1 - (1 - private$.blLevel() / 100) / 2)
      method <- private$.factorScoreMethod()
      fs <- if (identical(method, "EAPsum")) {
        if (private$.nested()) stop("EAP for sum scores is not available for nested logit models.")
        tryCatch(suppressWarnings(as.matrix(mirt::fscores(model, method = "EAPsum", full.scores = TRUE, full.scores.SE = TRUE,
                                                          verbose = FALSE))), error = function(e) NULL)
      } else if (private$.unipolar() && identical(method, "WML")) NULL
      else tryCatch(suppressWarnings(as.matrix(do.call(mirt::fscores, c(list(model, method = if (identical(method, "WML")) "WLE" else method,
                                                                          full.scores.SE = TRUE, verbose = FALSE),
                                                                     if (identical(method, "EAP")) private$.densityArgs())))),
                    error = function(e) NULL)
      cm <- model@Data$completely_missing
      if (!is.null(fs) && length(cm) && nrow(fs) == nrow(S) + length(cm)) fs <- fs[-cm, , drop = FALSE]
      if (is.null(fs) || ncol(fs) < 2 || nrow(fs) != nrow(S)) return(NULL)
      if (identical(method, "EAPsum")) fs[rowSums(!answered) > 0, ] <- NA_real_
      theta <- fs[, 1]; se <- fs[, 2]
      bad_est <- !is.finite(theta) | !is.finite(se)
      theta[bad_est] <- 0; se[bad_est] <- 0
      steps <- seq(-1, 1, length.out = 21)
      TH <- theta + outer(z * se, steps)
      E <- matrix(0, nrow(S), length(steps))
      for (k in seq_along(items)) {
        e <- matrix(private$.blExpectedItem(model, items[k], as.vector(TH)), nrow(S))
        E <- E + e * answered[, k]
      }
      L <- apply(E, 1, min); U <- apply(E, 1, max)
      L[!some | bad_est] <- NA_real_; U[!some | bad_est] <- NA_real_
      list(X = X, L = L, U = U, method = method)
    },

    .blUnits = function(model) {
      cutoff <- private$.blCutoff()
      if (is.null(cutoff) || !is.finite(cutoff)) return(list())
      rows <- private$.blRows(model)
      if (!private$.ggMulti(model))
        return(list(list(label = "", model = model, rows = rows, items = seq_len(ncol(model@Data$data)), cutoff = cutoff)))
      gm <- private$.groupModels(model)
      groups <- private$.personGroups(model)
      lapply(names(gm), function(g) list(label = g, group = g, model = gm[[g]], rows = which(!is.na(groups) & groups == g),
                                         items = seq_len(ncol(model@Data$data)), cutoff = cutoff))
    },
    .blUnitTitle = function() if (private$.ggGroupCount() > 1L) "Group" else NULL,

    .blCache = NULL,
    .blResult = function(model) {
      key <- paste(c(private$.modelSignature(), private$.blLevel(), unlist(lapply(private$.blUnits(model), function(u) c(u$label, u$cutoff)))),
                   collapse = "|")
      if (!is.null(private$.blCache) && identical(private$.blCache$key, key)) return(private$.blCache$value)
      units <- private$.blUnits(model)
      n_rows <- length(private$.blRows(model)) + length(model@Data$completely_missing)
      out <- lapply(units, function(u) {
        if (!is.null(u$group)) { private$.gview <- u$group; on.exit(private$.gview <- NULL) }
        problem <- NULL
        r <- tryCatch(private$.blCompute(u$model, u$items), error = function(e) { problem <<- conditionMessage(e); NULL })
        if (is.null(r)) return(list(label = u$label, cutoff = u$cutoff, failed = TRUE, problem = problem))
        c <- u$cutoff
        inside <- !is.na(r$L) & r$L <= c & c <= r$U
        ab <- !is.na(r$X) & r$X >= c & inside
        ba <- !is.na(r$X) & r$X < c & inside
        scored <- !is.na(r$X) & !is.na(r$L)
        flag <- rep(NA_real_, n_rows)
        flag[u$rows] <- ifelse(scored, as.numeric(ab | ba), NA_real_)
        list(label = u$label, cutoff = c, method = r$method, n = sum(scored), excluded = sum(!is.na(r$X)) - sum(scored),
             ab = sum(ab), ba = sum(ba), flag = flag, failed = FALSE)
      })
      private$.blCache <- list(key = key, value = out)
      out
    },

    .fillBorderline = function(model) {
      table <- private$.res()$Borderline
      if (is.null(table)) return(invisible())
      table$deleteRows()
      cutoff <- private$.blCutoffAny()
      table$setVisible(!is.null(cutoff))
      if (is.null(cutoff)) return(invisible())
      if (!isTRUE(private$.blCutoffValid())) {
        table$setError("The cutoff score must be a number.")
        return(invisible())
      }
      result <- tryCatch(private$.blResult(model), error = function(e) NULL)
      unit_title <- private$.blUnitTitle()
      if (!is.null(unit_title)) {
        col <- table$getColumn("unit")
        col$setTitle(unit_title)
        col$setVisible(TRUE)
      }
      if (is.null(result) || !length(result) || all(vapply(result, function(r) isTRUE(r$failed), TRUE))) {
        problems <- unique(unlist(lapply(result, `[[`, "problem")))
        table$setError(if (length(problems)) problems[1] else "The borderline examinees could not be computed for the selected model and data.")
        return(invisible())
      }
      pct <- function(x, n) if (n > 0) 100 * x / n else NA_real_
      add <- function(unit, key, ab, ba, n) {
        table$addRow(rowKey = paste(key, 1), values = list(unit = unit, row = "Above - Below", n = ab, pct = pct(ab, n)))
        table$addRow(rowKey = paste(key, 2), values = list(unit = unit, row = "Below - Above", n = ba, pct = pct(ba, n)))
        table$addRow(rowKey = paste(key, 3), values = list(unit = unit, row = "Total", n = ab + ba, pct = pct(ab + ba, n)))
      }
      ok <- Filter(function(r) !isTRUE(r$failed), result)
      for (k in seq_along(result)) {
        r <- result[[k]]
        if (isTRUE(r$failed)) next
        add(r$label, k, r$ab, r$ba, r$n)
      }
      if (length(ok) > 1 && private$.ggGroupCount() > 1L)
        add("All groups", "all", sum(vapply(ok, `[[`, 0, "ab")), sum(vapply(ok, `[[`, 0, "ba")), sum(vapply(ok, `[[`, 0, "n")))
      method <- ok[[1]]$method
      cuts <- unique(vapply(ok, function(r) format(r$cutoff), ""))
      method_text <- switch(method, EAPsum = "EAP for sum scores", EAP = "expected a posteriori", MAP = "maximum a posteriori",
                            ML = "maximum likelihood", WML = "weighted maximum likelihood", method)
      table$setNote("bl", NULL)
      excluded <- sum(vapply(ok, function(r) if (is.null(r$excluded)) 0 else r$excluded, 0))
      scored <- sum(vapply(ok, `[[`, 0, "n"))
      table$setNote("blpct", if (excluded > 0) paste0(
        excluded, " examinee", if (excluded == 1) " has" else "s have", " no result and ", if (excluded == 1) "is" else "are", " not counted (",
        if (identical(method, "EAPsum")) "missing responses: EAP for sum scores needs an answer to every item"
        else "no finite estimate of the latent trait", ")."))
      if (length(ok) < length(result))
        table$setNote("blfail", "Some of the borderline examinees could not be computed for the selected model and data.")
      invisible()
    },
    .blCutoffAny = function() private$.blCutoff(),
    .blCutoffValid = function() is.finite(private$.blCutoff()),

    .blFlagUnits = function() {
      cutoff <- private$.blCutoff()
      if (is.null(cutoff) || !is.finite(cutoff)) return(list())
      list(list(label = "", cutoff = cutoff))
    },

    .outputNames = c("factor_scores", "expected_test", "expected_item", "aberrant_flag", "person_fit", "guess_scores", "borderline_flag"),

    .modelSignature = function() {
      opts  <- self$options
      known <- private$.knownThetaVar()
      paste(c(private$.type(), as.character(opts$estimator),
              as.character(opts$iter), private$.dentype(),
              if (is.null(known)) "-" else known,
              paste(sort(private$.asChr(opts$items)), collapse = ","),
              private$.parsSignature(), private$.keySignature()),
            collapse = " | ")
    },

    .wantedOutputs = function() {
      opts   <- self$options
      wanted <- list(factor_scores = list(), expected_test = list(),
                     expected_item = list(), aberrant_flag = list(), person_fit = list(), guess_scores = list(), borderline_flag = list())
      if (!private$.itemsReady())
        return(wanted)

      model  <- private$.modelName()
      method <- private$.saveScoreMethod()
      theta  <- private$.thetaMethod()
      sig    <- private$.modelSignature()
      entry  <- function(out, key, title, description, measure = "continuous", item = NULL)
        list(out = out, key = key, title = title, description = description,
             measure = measure, item = item)

      if (isTRUE(opts$factor_scores) && !is.null(method))
        wanted$factor_scores <- list(entry("factor_scores",
          paste("factor scores", method, sig, sep = " # "), "Factor score",
          sprintf("%s factor scores for %s", method, model)))

      if (isTRUE(opts$expected_test))
        wanted$expected_test <- list(entry("expected_test",
          paste("expected test score", theta, sig, sep = " # "), "Expected test score",
          sprintf("Expected test score for %s, based on %s factor scores", model, theta)))

      if (isTRUE(opts$expected_item)) {
        items  <- private$.asChr(opts$items)
        chosen <- private$.asChr(opts$exp_items)
        chosen <- chosen[chosen %in% items]
        wanted$expected_item <- lapply(chosen, function(item) entry("expected_item",
          paste("expected item score", item, theta, sig, sep = " # "),
          paste("Expected score -", item),
          sprintf("Expected score on item %s for %s, based on %s factor scores", item, model, theta),
          item = item))
      }

      stat <- private$.pfStat("fit")
      if (isTRUE(opts$person_fit) && !is.null(stat) && !is.null(private$.pfFunction(stat))) {
        label <- private$.pfNames[[stat]]
        wanted$person_fit <- list(entry("person_fit",
          paste("person fit", stat, sig, sep = " # "), paste("Person fit -", label),
          sprintf("Person-fit statistic %s (PerFit::%s) for %s", label, private$.pfFunction(stat), model)))
      }
      stat <- private$.pfStat("flag")
      if (isTRUE(opts$aberrant_flag) && !is.null(stat) && !is.null(private$.pfFunction(stat))) {
        label <- private$.pfNames[[stat]]
        rule  <- private$.pfRule(stat)
        if (!is.null(rule))
          wanted$aberrant_flag <- list(entry("aberrant_flag",
            paste("aberrant response flag", stat, rule$key, sig, sep = " # "),
            paste("Aberrant response flag -", label),
            sprintf("Aberrant response flag for %s, based on %s (PerFit::%s; %s): 1 if flagged, 0 otherwise",
                    model, label, private$.pfFunction(stat), rule$text),
            "nominal"))
      }

      if (isTRUE(private$.ggOption("borderline_flag")))
        wanted$borderline_flag <- lapply(private$.blFlagUnits(), function(u) within(entry("borderline_flag",
          paste("borderline flag", u$label, u$cutoff, private$.blLevel(), sig, sep = " # "),
          if (nzchar(u$label)) paste("Borderline examinee flag -", u$label) else "Borderline examinee flag",
          sprintf(paste0("Borderline examinee flag for %s%s: 1 if the observed score is on one side of the cutoff score %s and the %s%% ",
                         "interval of the expected score includes the cutoff, 0 otherwise"),
                  model, if (nzchar(u$label)) paste0(" (", u$label, ")") else "", format(u$cutoff), private$.blLevel()),
          "nominal"), unit <- if (nzchar(u$label)) u$label else NULL))

      if (isTRUE(opts$guess_scores) && private$.guessSaveWanted())
        wanted$guess_scores <- list(entry("guess_scores",
          paste("advantage due to guessing", sig, sep = " # "), "Advantage due to guessing",
          sprintf(paste0("Advantage due to guessing for %s: the expected test score of the person under the model minus ",
                         "the one under the model without the lower asymptote"), model)))

      wanted
    },

    .outputEnv = function(out) {
      env <- tryCatch(out$.__enclos_env__$private, error = function(e) NULL)
      fields <- c(".keys", ".names", ".titles", ".descriptions", ".measureTypes",
                  ".stales", ".values", ".rowNums")
      if (is.environment(env) && all(fields %in% names(env))) env else NULL
    },

    .setOutputDescription = function(name, key, description) {
      env <- private$.outputEnv(private$.res()[[name]])
      if (is.null(env))
        return(invisible())
      have <- vapply(as.list(env$.keys), function(k) paste(k, collapse = ""), "")
      at <- match(key, have)
      if (!is.na(at))
        env$.descriptions[[at]] <- description
      invisible()
    },

    .numberedTitle = function(title, used) {
      if (!title %in% used)
        return(title)
      n <- 1L
      while (sprintf("%s (%d)", title, n) %in% used)
        n <- n + 1L
      sprintf("%s (%d)", title, n)
    },

    .syncOutput = function(name, wanted) {
      out <- private$.res()[[name]]
      env <- private$.outputEnv(out)
      chr <- function(x) as.character(unlist(x))

      if (is.null(env)) {
        if (length(wanted) > 0)
          out$set(lapply(wanted, function(w) w$key),
                  vapply(wanted, function(w) w$title, ""),
                  vapply(wanted, function(w) w$description, ""),
                  vapply(wanted, function(w) w$measure, ""))
        return(invisible())
      }

      names  <- chr(env$.names)
      keys   <- as.list(env$.keys)
      titles <- chr(env$.titles)
      descs  <- chr(env$.descriptions)
      types  <- chr(env$.measureTypes)
      stales <- as.logical(env$.stales)

      synced <- tryCatch(self$options$option(name)$synced, error = function(e) NULL)
      keep   <- if (is.null(synced)) rep(TRUE, length(names)) else names %in% chr(synced)
      keys   <- keys[keep]; titles <- titles[keep]; descs <- descs[keep]
      types  <- types[keep]; stales <- stales[keep]

      wkeys  <- vapply(wanted, function(w) w$key, "")
      have   <- vapply(keys, function(k) paste(k, collapse = ""), "")
      stales[!have %in% wkeys] <- FALSE

      for (w in wanted) {
        if (w$key %in% have)
          next
        keys   <- c(keys, list(w$key))
        titles <- c(titles, private$.numberedTitle(w$title, titles))
        descs  <- c(descs, w$description)
        types  <- c(types, w$measure)
        stales <- c(stales, TRUE)
        have   <- c(have, w$key)
      }

      out$set(keys, titles, descs, types)
      env$.stales <- stales
      invisible()
    },

    .syncOutputs = function() {
      wanted <- private$.wantedOutputs()
      for (name in private$.outputNames)
        private$.syncOutput(name, wanted[[name]])
    },

    .dropPendingOutputs = function() {
      for (name in private$.outputNames) {
        env <- private$.outputEnv(private$.res()[[name]])
        if (is.null(env))
          next
        stale <- as.logical(env$.stales)
        if (any(stale))
          private$.dropOutputs(name, vapply(as.list(env$.keys)[stale], function(k) paste(k, collapse = ""), ""))
      }
    },

    .dropOutputs = function(name, keys) {
      out <- private$.res()[[name]]
      env <- private$.outputEnv(out)
      if (is.null(env) || length(keys) == 0)
        return(invisible())
      have <- vapply(as.list(env$.keys), function(k) paste(k, collapse = ""), "")
      keep <- !have %in% keys
      if (all(keep))
        return(invisible())
      chr    <- function(x) as.character(unlist(x))
      values <- env$.values[keep]; rows <- env$.rowNums; stales <- as.logical(env$.stales)[keep]
      out$set(as.list(env$.keys)[keep], chr(env$.titles)[keep], chr(env$.descriptions)[keep],
              chr(env$.measureTypes)[keep])
      env$.stales <- stales
      env$.values <- values
      env$.rowNums <- rows
      invisible()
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


    .pfNames = c(lz = "lz", lzstar = "lz*", G = "Guttman errors",
                 Gnormed = "Normed Guttman errors", NCI = "NCI", Csato = "C",
                 Cstar = "C*", U3 = "U3", ZU3 = "ZU3"),

    .pfFunctions = list(
      dichotomous = c(lz = "lz", lzstar = "lzstar", G = "G", Gnormed = "Gnormed",
                      NCI = "NCI", Csato = "C.Sato", Cstar = "Cstar", U3 = "U3", ZU3 = "ZU3"),
      polytomous  = c(lz = "lzpoly", G = "Gpoly", Gnormed = "Gnormed.poly", U3 = "U3poly")),

    .pfLowerTail = c("lz", "lzstar", "NCI"),

    .pfFromParameters = c("lz", "lzstar"),

    .pfKind = function() {
      type <- private$.type()
      if (type %in% c("Rasch", "2PL", "3PL"))
        "dichotomous"
      else if (type %in% c("graded", "gpcmIRT"))
        "polytomous"
      else
        NULL
    },

    .pfStat = function(which = "fit") {
      stat <- as.character(if (identical(which, "flag")) self$options$flag_stat else self$options$pf_stat)
      if (length(stat) == 1 && stat %in% names(private$.pfNames)) stat else NULL
    },

    .pfFunction = function(stat) {
      kind <- private$.pfKind()
      if (is.null(kind) || is.null(stat))
        return(NULL)
      fun <- private$.pfFunctions[[kind]][stat]
      if (is.na(fun)) NULL else unname(fun)
    },

    .pfUnavailableNote = function(stat) {
      if (is.null(private$.pfKind()))
        return(paste0("Person fit is only available for the 1-, 2- and 3-parameter logistic models ",
                      "(lower asymptote), the graded response model and the generalized partial credit model."))
      if (is.null(private$.pfFunction(stat)))
        return(sprintf("The person-fit statistic %s is only available for dichotomous items.",
                       private$.pfNames[[stat]]))
      if (private$.parsCalibrated() && !(stat %in% private$.pfFromParameters))
        return(sprintf(paste0("With calibrated item parameters only the statistics that are computed from the item ",
                              "parameters are available (lz, and lz* for dichotomous items): %s ranks the items by the ",
                              "responses of a sample."),
                       private$.pfNames[[stat]]))
      NULL
    },

    .pfRule = function(stat) {
      if (identical(as.character(self$options$flag_rule), "user")) {
        value <- private$.parsNumber(self$options$flag_user)
        if (is.null(value) || is.na(value))
          return(NULL)
        cutoff <- if (stat %in% private$.pfLowerTail) -abs(value) else abs(value)
        return(list(kind = "user", key = format(cutoff), cutoff = cutoff,
                    text = sprintf("beyond %s", format(cutoff))))
      }
      level <- suppressWarnings(as.numeric(self$options$flag_level))
      if (length(level) != 1 || !is.finite(level) || level <= 0 || level >= 100)
        return(NULL)
      list(kind = "bootstrap", key = paste0("bootstrap ", format(level)), level = level / 100,
           text = sprintf("bootstrap cut-off, %s%% significance level", format(level)))
    },

    .pfRuleNote = function() {
      if (identical(as.character(self$options$flag_rule), "user"))
        "Enter the cut-off of the user-specified flagging rule."
      else
        "Enter a significance level between 0 and 100 for the bootstrap flagging rule."
    },

    .pfCompute = function(fitted_model, stat) {
      kind <- private$.pfKind()
      fun  <- private$.pfFunction(stat)
      if (is.null(kind) || is.null(fun))
        return(NULL)

      data <- fitted_model@Data
      X    <- if (private$.parsCalibrated()) data$data else sweep(data$data, 2, data$mins)
      n    <- nrow(data$data) + length(data$completely_missing)
      keep <- setdiff(seq_len(n), data$completely_missing)
      if (length(keep) != nrow(X))
        return(NULL)

      args <- list(matrix = X)
      if (identical(kind, "polytomous"))
        args$Ncat <- if (private$.parsCalibrated()) as.integer(max(data$K))
                     else as.integer(max(X, na.rm = TRUE)) + 1L

      if (stat %in% c("lz", "lzstar")) {
        cf <- mirt::coef(fitted_model, IRTpars = TRUE, simplify = TRUE)$items
        if (identical(kind, "dichotomous")) {
          args$IP <- cbind(a = cf[, "a"], b = cf[, "b"], c = cf[, "g"])
        } else {
          thresholds <- cf[, grepl("^b[0-9]+$", colnames(cf)), drop = FALSE]
          slope <- cf[, intersect(c("a", "a1"), colnames(cf))[1]]
          args$IP <- cbind(thresholds, slope)
          if (ncol(args$IP) != args$Ncat)
            return(NULL)
          args$IRT.PModel <- if (identical(private$.type(), "graded")) "GRM" else "GPCM"
        }
      }

      padded <- 0L
      if (identical(kind, "polytomous") && private$.parsCalibrated() &&
          !all(vapply(seq_len(ncol(X)), function(j) all((seq_len(args$Ncat) - 1) %in% X[, j]), TRUE))) {
        padded <- as.integer(args$Ncat)
        args$matrix <- rbind(X, matrix(rep(seq_len(padded) - 1, each = ncol(X)), nrow = padded, byrow = TRUE,
                                       dimnames = list(NULL, colnames(X))))
        rownames(args$matrix) <- NULL
      }

      pf <- suppressWarnings(suppressMessages(do.call(getExportedValue("PerFit", fun), args)))
      if (padded > 0L) {
        rows <- seq_len(nrow(X))
        pf$Matrix <- pf$Matrix[rows, , drop = FALSE]
        pf$PFscores <- pf$PFscores[rows, , drop = FALSE]
        if (length(pf$Ability) == nrow(X) + padded) pf$Ability <- pf$Ability[rows]
      }
      scores <- rep(NA_real_, n)
      scores[keep] <- as.numeric(unlist(pf$PFscores))
      scores[!is.finite(scores)] <- NA_real_
      list(pf = pf, scores = scores, keep = keep, n = n)
    },

    .pfObjectSingle = function(fitted_model, stat) {
      if (is.null(private$.pfCache[[stat]])) {
        result <- tryCatch(private$.pfCompute(fitted_model, stat), error = function(e) NULL)
        private$.pfCache[[stat]] <- if (is.null(result)) list(failed = TRUE) else result
      }
      if (isTRUE(private$.pfCache[[stat]]$failed)) NULL else private$.pfCache[[stat]]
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

    .saveVariables = function(fitted_model) {
      res  <- private$.res()
      opts <- self$options
      note <- function(key, text) res$Coefs$setNote(key, text)
      note("scores", NULL)
      note("expected", NULL)
      note("aberrant", NULL)
      note("scale", NULL)
      note("guess", NULL)
      scoreNotes <- character()
      pfNotes    <- character()

      rows   <- rownames(self$data)
      wanted <- private$.wantedOutputs()

      if (!private$.nested() && (isTRUE(opts$expected_test) || (isTRUE(opts$expected_item) && length(wanted$expected_item) > 0))) {
        mins <- tryCatch(as.numeric(fitted_model@Data$mins), error = function(e) NULL)
        if (!is.null(mins) && any(mins != 0, na.rm = TRUE)) {
          shifted <- private$.asChr(opts$items)[which(mins != 0)]
          note("scale", NULL)
        }
      }

      if (isTRUE(opts$expected_item) && length(wanted$expected_item) == 0)
        note("expected", "Select the items whose expected scores are to be saved.")

      refit <- isTRUE(private$.modelRefitted)
      todo  <- lapply(wanted, function(entries) Filter(function(w) {
        refit || res[[w$out]]$isNotFilled(w$key)
      }, entries))

      if (length(todo$factor_scores) + length(todo$expected_test) + length(todo$expected_item) > 0) {
        theta <- private$.thetaScores(fitted_model, private$.thetaMethod(), rows)
        if (is.null(theta)) {
          scoreNotes <- c(scoreNotes, if (private$.unipolar() && identical(private$.thetaMethod(), "WML"))
            "Weighted maximum likelihood scores are not available for the unipolar log-logistic model."
          else
            "The factor scores could not be computed for the selected model and data.")
        } else {
          known <- is.finite(theta)

          for (w in todo$factor_scores) {
            res$factor_scores$setValues(theta, key = w$key)
            res$factor_scores$setRowNums(rows)
          }

          for (w in todo$expected_test) {
            values <- private$.expectedForPersons(fitted_model, theta, known, function(m, th)
              if (private$.nested())
                rowSums(private$.correctProb(m, seq_len(ncol(m@Data$data)), th))
              else
                mirt::expected.test(m, matrix(th, ncol = 1)))
            res$expected_test$setValues(values, key = w$key)
            res$expected_test$setRowNums(rows)
          }

          if (length(todo$expected_item) > 0) {
            items <- private$.asChr(opts$items)
            mins  <- fitted_model@Data$mins
            for (w in todo$expected_item) {
              i <- match(w$item, items)
              values <- private$.expectedForPersons(fitted_model, theta, known, function(m, th)
                if (private$.nested())
                  private$.correctProb(m, i, th)[, 1]
                else
                  mirt::expected.item(mirt::extract.item(m, i), matrix(th, ncol = 1), mins[i]))
              res$expected_item$setValues(values, key = w$key)
            }
            res$expected_item$setRowNums(rows)
          }
        }
      }

      if (isTRUE(opts$factor_scores) && is.null(private$.saveScoreMethod()))
        scoreNotes <- c(scoreNotes, "Select a factor score method to save the factor scores.")

      if (isTRUE(opts$person_fit)) {
        stat <- private$.pfStat("fit")
        if (is.null(stat)) {
          pfNotes <- c(pfNotes, "Select a person-fit statistic to save the person fit.")
        } else if (!is.null(private$.pfUnavailableNote(stat))) {
          pfNotes <- c(pfNotes, private$.pfUnavailableNote(stat))
        } else if (length(todo$person_fit) > 0) {
          object <- private$.pfObject(fitted_model, stat)
          if (is.null(object)) {
            pfNotes <- c(pfNotes, sprintf("The person-fit statistic %s could not be computed for the selected model and data.",
                                          private$.pfNames[[stat]]))
          } else {
            for (w in todo$person_fit) {
              res$person_fit$setValues(object$scores, key = w$key)
              res$person_fit$setRowNums(rows)
            }
          }
        }
      }

      if (isTRUE(opts$aberrant_flag)) {
        stat <- private$.pfStat("flag")
        if (is.null(stat)) {
          pfNotes <- c(pfNotes, "Select a person-fit statistic for the aberrant response flag.")
        } else if (!is.null(private$.pfUnavailableNote(stat))) {
          pfNotes <- c(pfNotes, private$.pfUnavailableNote(stat))
        } else if (is.null(private$.pfRule(stat))) {
          pfNotes <- c(pfNotes, private$.pfRuleNote())
        } else if (length(todo$aberrant_flag) > 0) {
          rule   <- private$.pfRule(stat)
          object <- private$.pfObject(fitted_model, stat)
          if (is.null(object)) {
            pfNotes <- c(pfNotes, sprintf("The person-fit statistic %s could not be computed for the selected model and data.",
                                          private$.pfNames[[stat]]))
          } else {
            for (w in todo$aberrant_flag) {
              flagged <- private$.aberrantFlags(object, rule, fitted_model)
              if (is.null(flagged)) {
                pfNotes <- c(pfNotes, paste0("The aberrant response flag could not be computed: PerFit could not ",
                                             "find the cut-off (with missing data this can happen in the bootstrap)."))
              } else {
                res$aberrant_flag$setValues(flagged$flags, key = w$key)
                res$aberrant_flag$setRowNums(rows)
                private$.setOutputDescription("aberrant_flag", w$key,
                  sprintf("%s; cut-off %s", w$description, private$.cutoffText(flagged$cutoff)))
              }
            }
          }
        }
      }

      if (isTRUE(opts$guess_scores) && private$.guessSaveWanted() && length(todo$guess_scores) > 0) {
        state <- res$guessState$state
        advantage <- if (!is.null(state) && identical(state$status, "ok")) state$advantage else NULL
        if (is.null(advantage) || nrow(advantage) != length(rows)) {
          note("guess", if (!is.null(state) && !identical(state$status, "ok") && !is.null(state$problem)) state$problem
                        else "The advantage due to guessing could not be computed for the selected model and data.")
        } else {
          values <- rowSums(advantage, na.rm = TRUE)
          values[rowSums(!is.na(advantage)) == 0] <- NA_real_
          for (w in todo$guess_scores) {
            res$guess_scores$setValues(as.numeric(values), key = w$key)
            res$guess_scores$setRowNums(rows)
          }
        }
      }

      if (length(todo$borderline_flag) > 0) {
        result <- tryCatch(private$.blResult(fitted_model), error = function(e) NULL)
        for (w in todo$borderline_flag) {
          pick <- if (is.null(result)) list() else if (is.null(w$unit)) result else Filter(function(r) identical(r$label, w$unit), result)
          pick <- Filter(function(r) !isTRUE(r$failed), pick)
          if (!length(pick)) next
          flag <- Reduce(function(a, b) ifelse(is.na(a), b, a), lapply(pick, `[[`, "flag"))
          if (length(flag) == length(rows)) {
            res$borderline_flag$setValues(flag, key = w$key)
            res$borderline_flag$setRowNums(rows)
          }
        }
      }

      if (isTRUE(opts$guess_scores) && !private$.guessAvailable())
        note("guess", if (private$.parsCalibrated()) "The advantage due to guessing is not available with calibrated item parameters."
                      else paste0("The advantage due to guessing is available for the 3-parameter logistic model (lower asymptote) ",
                                  "and the 4-parameter logistic model."))

      if (length(scoreNotes) > 0)
        note("scores", paste(unique(scoreNotes), collapse = " "))
      if (length(pfNotes) > 0)
        note("aberrant", paste(unique(pfNotes), collapse = " "))
    },


    .polytomousType = function() {
      self$options$itemtype %in% c("graded", "gpcmIRT", "nominal", "ggum", "ghcm", "ULL") ||
        private$.nested()
    },

    .categoryInfo = function() {
      isTRUE(self$options$cic) && isTRUE(self$options$iic) && private$.polytomousType()
    },

    .facetLayout = function(n) {
      columns <- if (n <= 3) n else ceiling(sqrt(n))
      c(columns, ceiling(n / columns))
    },

    .sizeImages = function() {
      res <- private$.res()
      n   <- if (private$.itemsReady()) length(private$.plotIndices()) else 1L

      size <- function(layout, cell, extra = 0)
        c(max(450, 90 + extra + cell[1] * layout[1]), max(400, 110 + cell[2] * layout[2]))

      facet  <- n > 1 && private$.facetItems()
      layout <- private$.facetLayout(n)

      shrink <- if (private$.ggCurves()) 0.82 else 1
      resize <- function(image, size) if (!is.null(image)) image$setSize(round(shrink * size[1]), round(shrink * size[2]))
      resizeC <- function(image, size) resize(image, 0.9 * size)

      if (private$.ggCurves()) {
        several <- n > 1 && !facet
        cols <- min(2L, n); rows <- ceiling(n / cols)
        wrap <- c(120 + 255 * cols, 130 + 240 * rows)
        if (isTRUE(self$options$facet_cats)) {
          k <- private$.ggCategoryCount()
          resizeC(res$ccc_plot, if (facet) c(640, max(500, 130 + 230 * n))
                               else c(120 + 255 * min(2L, k), 130 + 240 * ceiling(k / 2) + (if (n > 1) 90 else 0)))
        } else {
          resizeC(res$ccc_plot, if (facet) wrap + c(0, 90) else if (several) c(560, 660) else c(520, 580))
        }
        resizeC(res$icc_plot, if (facet) wrap else if (several) c(560, 600) else c(520, 520))
        for (extra in c("occ_plot", "pid_plot"))
          if (!is.null(res[[extra]]))
            resizeC(res[[extra]], if (facet) wrap + c(0, 90) else if (several) c(560, 660) else c(520, 580))
        if (!is.null(res$scc_plot)) {
          by_direction <- isTRUE(self$options$scc_facet)
          resizeC(res$scc_plot, if (by_direction && facet) c(660, 130 + 240 * n + 60)
                               else if (by_direction) c(660, if (several) 560 + 200 * private$.ggCategoryCount() else 560)
                               else if (facet) wrap + c(0, 120) else if (several) c(640, 700) else c(560, 620))
        }
        resize(res$iic_plot, if (facet) wrap else if (several) c(560, 600) else c(520, 520))
        for (single in c("tcc_plot", "tic_plot", "rxx_plot", "test_fit_curve_plot", "testfit_plot", "distractor_plot"))
          if (!is.null(res[[single]]))
            resize(res[[single]], c(520, if (single %in% c("test_fit_curve_plot", "testfit_plot", "distractor_plot")) 580 else 520))
        if (is.function(private$.difPlotItems)) {
          n_dif <- max(1L, length(tryCatch(private$.difPlotItems(), error = function(e) 1L)))
          resize(res$dif_plot_img, c(520, 120 + 380 * n_dif))
          resize(res$dtf_plot_img, c(520, 500))
        }
        resize(res$prf_plot, c(520, 520))
        resize(res$pfit_plot, c(520, if (private$.ggGroupCount() > 1L) 560 else 500))
        n_all <- if (private$.itemsReady()) length(private$.asChr(self$options$items)) else 10L
        resize(res$guess_plot, c(max(560, 160 + 36 * n_all), 560))
        G <- private$.ggGroupCount()
        if (G > 1L) {
          by_groups <- private$.ggFacetGroups()
          k <- private$.ggCategoryCount()
          cats <- isTRUE(self$options$facet_cats)
          gwrap <- c(120 + 255 * min(2L, G), 130 + 240 * ceiling(G / 2))
          grid <- function(cols, rows, w = 220, h = 210) c(120 + w * cols, 130 + h * rows)
          if (by_groups) {
            resizeC(res$icc_plot, if (facet) grid(G, n) else gwrap + c(0, if (several) 60 else 0))
            resize(res$iic_plot, if (facet) grid(G, n) else gwrap + c(0, if (several) 60 else 0))
            resizeC(res$ccc_plot, if (facet && cats) grid(G * k, n, 180, 190) + c(0, 90) else if (cats) grid(k, G) + c(0, 90)
                                 else if (facet) grid(G, n) + c(0, 90) else gwrap + c(0, 90 + (if (several) 60 else 0)))
          } else {
            resizeC(res$icc_plot, if (facet) wrap + c(0, 60) else c(560, if (several) 660 else 580))
            resize(res$iic_plot, if (facet) wrap + c(0, 60) else c(560, if (several) 660 else 580))
            resizeC(res$ccc_plot, if (cats && facet) c(640, max(500, 130 + 230 * n) + 60)
                                 else if (cats) c(120 + 255 * min(2L, k), 130 + 240 * ceiling(k / 2) + 150)
                                 else if (facet) wrap + c(0, 150) else c(560, if (several) 720 else 640))
          }
          for (single in c("tcc_plot", "tic_plot", "rxx_plot", "test_fit_curve_plot", "infoloss_plot"))
            if (!is.null(res[[single]])) resize(res[[single]], c(540, 600))
          if (!is.null(res$testfit_plot)) resize(res$testfit_plot, c(540, 130 + 260 * G))
        }
        private$.ggImageTitles(n)
      } else {
      resize(res$ccc_plot,
             if (facet) size(layout, c(200, 190), extra = 90) else c(450, 450))
      resize(res$icc_plot,
             if (facet) size(layout, c(200, 190)) else c(450, 450))
      resize(res$iic_plot,
             if (n > 1 && private$.categoryInfo()) size(layout, c(250, 220), extra = 90)
             else if (facet) size(layout, c(200, 190))
             else c(450, 450))
      }

      n_fit <- if (private$.itemsReady() && private$.fitItemsChosen())
        length(private$.fitIndices()) else 1L
      resize(res$itemfit_plot, c(450, max(450, 330 * n_fit * private$.nGroups())))
      resize(res$catfit_plot, c(450, max(450, 330 * n_fit * private$.nGroups())))
      if (private$.ggCurves()) {
        n_fit <- n_fit * private$.ggGroupCount()
        wide <- if (private$.ggGroupCount() > 1L) 80 else 0
        resize(res$itemfit_plot, c(560 + wide, 600 * n_fit))
        resize(res$catfit_plot, if (isTRUE(self$options$catfit_facet)) c(700 + wide, 650 * n_fit) else c(560 + wide, 660 * n_fit))
      }

      n_all <- if (private$.itemsReady()) length(private$.asChr(self$options$items)) else 2L
      resize(res$wright_plot, c(max(550, 250 + 18 * n_all), 450))
      resize(res$guttman_plot, c(max(600, 200 + 36 * n_all), 500))
      resize(res$modal_plot, c(550, max(320, 150 + 140 * n)))
      resize(res$guess_plot, c(max(450, 120 + 30 * n_all), 450))
      private$.sizeDifImages()
      if (private$.ggCurves()) {
        resize(res$wright_plot, c(max(620, 300 + 28 * n_all), 580))
        resize(res$guttman_plot, c(max(720, 240 + 56 * n_all), 660))
        resize(res$modal_plot, c(640, 140 + 300 * n))
        for (single in c("ab_plot", "theta_plot", "infoloss_plot"))
          if (!is.null(res[[single]])) resize(res[[single]], c(560, 540))
        if (private$.ggGroupCount() > 1L) {
          resize(res$modal_plot, c(640, 230 + 345 * n))
          for (single in c("ab_plot", "theta_plot", "infoloss_plot"))
            if (!is.null(res[[single]])) resize(res[[single]], c(560, 600))
          resize(res$wright_plot, c(max(660, 300 + 40 * n_all), 640))
        }
      }
      if (is.function(private$.mdSizeImages)) try(private$.mdSizeImages(), silent = TRUE)
    },

    .noEnvelope = function() private$.type() %in% c("ggum", "gum", "grsm"),

    .envelopeModelSingle = function() {
      if (!private$.ciWanted())
        return(NULL)
      if (private$.noEnvelope())
        return(NULL)
      state <- private$.res()$seModelState$state
      if (is.null(state) || !identical(state$status, "ok"))
        return(NULL)
      state$model
    },

    .itemPlot1 = function(model, index, type, range = c(-6, 6)) {
      envelope <- private$.envelopeModel()
      if (!is.null(envelope)) {
        figure <- tryCatch(
          private$.withFixedSeed(
            mirt::itemplot(envelope, index, type = type, CE = TRUE,
                           CEalpha = 1 - private$.ciLevel() / 100, theta_lim = range),
            seed = private$.seedValue()),
          error = function(e) NULL)
        if (!is.null(figure))
          return(private$.groupTheme(figure))
      }
      private$.groupTheme(mirt::itemplot(model, index, type = type, theta_lim = range))
    },

    .itemPlot = function(model, type, index, range = c(-6, 6)) {
      facet <- private$.facetItems()
      args <- list(model, type = type, which.items = index, facet_items = facet,
                   as.table = TRUE, theta_lim = range)
      if (facet)
        args$layout <- private$.facetLayout(length(index))
      figure <- do.call(plot, args)
      if (facet) private$.groupTheme(figure) else figure
    },

    .scorePlotSingle = function(model, index, range = c(-6, 6)) {
      facet <- private$.facetItems()
      theta <- seq(range[1], range[2], length.out = 200)
      Theta <- matrix(theta, ncol = 1)
      names <- colnames(model@Data$data)
      mins  <- model@Data$mins
      maxs  <- mirt::extract.mirt(model, "K") + mins - 1

      score <- lapply(index, function(i) {
        mirt::expected.item(mirt::extract.item(model, i), Theta, mins[i])
      })
      curves <- data.frame(
        S = unlist(score),
        Theta = rep(theta, length(index)),
        item = factor(rep(names[index], each = length(theta)), levels = names[index]))

      low  <- min(mins[index])
      high <- max(maxs[index])
      if (facet) {
        bump <- (high - low) / 15
        lattice::xyplot(S ~ Theta | item, curves, ylim = c(low - bump, high + bump),
               xlab = expression(theta), ylab = expression(S(theta)), type = "l",
               main = "Expected Item Score", as.table = TRUE,
               layout = private$.facetLayout(length(index)),
               par.strip.text = list(cex = 0.7),
               par.settings = list(strip.background = list(col = "#9ECAE1"),
                                   strip.border = list(col = "black")))
      } else {
        lattice::xyplot(S ~ Theta, curves, groups = curves$item,
               ylim = c(low - 0.1, high + 0.1),
               xlab = expression(theta), ylab = expression(S(theta)), type = "l",
               main = "Expected Item Score",
               auto.key = list(space = "right", points = FALSE, lines = TRUE))
      }
    },

    .correctPlotSingle = function(model, index, range = c(-6, 6)) {
      facet <- private$.facetItems()
      theta <- seq(range[1], range[2], length.out = 200)
      names <- colnames(model@Data$data)
      curves <- data.frame(
        P = as.vector(private$.correctProb(model, index, theta)),
        Theta = rep(theta, length(index)),
        item = factor(rep(names[index], each = length(theta)), levels = names[index]))
      if (facet) {
        lattice::xyplot(P ~ Theta | item, curves, ylim = c(-0.05, 1.05),
               xlab = expression(theta), ylab = expression(P(theta)), type = "l",
               main = "Item Characteristic Curves", as.table = TRUE,
               layout = private$.facetLayout(length(index)),
               par.strip.text = list(cex = 0.7),
               par.settings = list(strip.background = list(col = "#9ECAE1"),
                                   strip.border = list(col = "black")))
      } else {
        lattice::xyplot(P ~ Theta, curves, groups = curves$item, ylim = c(-0.05, 1.05),
               xlab = expression(theta), ylab = expression(P(theta)), type = "l",
               main = if (length(index) == 1) paste("Item Characteristic Curve:", names[index])
                      else "Item Characteristic Curves",
               auto.key = if (length(index) > 1)
                 list(space = "right", points = FALSE, lines = TRUE) else FALSE)
      }
    },

    .correctTCCSingle = function(model, range = c(-6, 6)) {
      theta <- seq(range[1], range[2], length.out = 200)
      n <- ncol(model@Data$data)
      curve <- data.frame(T = rowSums(private$.correctProb(model, seq_len(n), theta)), Theta = theta)
      lattice::xyplot(T ~ Theta, curve, type = "l", ylim = c(-0.05 * n, 1.05 * n),
             xlab = expression(theta), ylab = expression(T(theta)),
             main = "Expected Total Score")
    },

    .thetaGrid = function(range, n) {
      if (private$.unipolar())
        exp(seq(log(range[1]), log(range[2]), length.out = n))
      else
        seq(range[1], range[2], length.out = n)
    },

    .infoPlotSingle = function(model, index, range = c(-6, 6)) {
      facet <- private$.facetItems()
      theta <- private$.thetaGrid(range, 200)
      Theta <- matrix(theta, ncol = 1)
      names <- colnames(model@Data$data)
      info  <- lapply(index, function(i) mirt::iteminfo(mirt::extract.item(model, i), Theta))
      curves <- data.frame(
        I = unlist(info),
        Theta = rep(theta, length(index)),
        item = factor(rep(names[index], each = length(theta)), levels = names[index]))
      if (facet) {
        lattice::xyplot(I ~ Theta | item, curves, xlab = expression(theta), ylab = expression(I(theta)),
               type = "l", main = "Item Information Trace Lines", as.table = TRUE,
               layout = private$.facetLayout(length(index)),
               par.strip.text = list(cex = 0.7),
               par.settings = list(strip.background = list(col = "#9ECAE1"),
                                   strip.border = list(col = "black")))
      } else {
        lattice::xyplot(I ~ Theta, curves, groups = curves$item, xlab = expression(theta),
               ylab = expression(I(theta)), type = "l", main = "Item Information Trace Lines",
               auto.key = list(space = "right", points = FALSE, lines = TRUE))
      }
    },

    .drawCategoryInfo = function(model, index, range = c(-6, 6)) {
      layout <- private$.facetLayout(length(index))
      names  <- private$.asChr(self$options$items)
      for (k in seq_along(index)) {
        panel <- itemplot(model, index[k], type = "infocat", main = names[index[k]],
                          theta_lim = range)
        print(private$.shade(panel),
              split = c((k - 1) %% layout[1] + 1, (k - 1) %/% layout[1] + 1,
                        layout[1], layout[2]),
              more = k < length(index))
      }
    },

    .ggImageTitles = function(n) {
      res <- private$.res()
      title <- function(name, text) if (!is.null(res[[name]])) res[[name]]$setTitle(text)
      several <- n > 1
      n_fit <- if (private$.fitItemsChosen()) length(private$.fitIndices()) else 1L
      title("icc_plot", if (several) "Item characteristic curves" else "Item characteristic curve")
      title("ccc_plot", "Category characteristic curves")
      title("occ_plot", "Operating characteristic curves")
      title("scc_plot", "Subjective category characteristic curves")
      title("pid_plot", if (several) "Item-person distance response functions" else "Item-person distance response function")
      title("iic_plot", if (private$.categoryInfo()) "Item and category information curves" else if (several) "Item information curves" else "Item information curve")
      title("tcc_plot", "Test characteristic curve")
      title("tic_plot", if (isTRUE(self$options$tic_se)) "Test information curve and standard error" else "Test information curve")
      title("rxx_plot", "Conditional reliability function")
      title("infoloss_plot", "Test information loss")
      title("distractor_plot", "Information gained from distractors")
      title("itemfit_plot", if (n_fit > 1) "Item fit plots" else "Item fit plot")
      title("catfit_plot", if (n_fit > 1) "Category fit plots" else "Category fit plot")
      title("test_fit_curve_plot", "Test fit plot")
      title("testfit_plot", "Expected vs. observed test score distribution")
      title("theta_plot", "Latent trait distribution")
      title("ab_plot", "Discrimination-difficulty plot")
      title("wright_plot", "Item-person map")
      title("guttman_plot", "Guttman scalogram")
      title("modal_plot", "Modal categories")
    },

    .ggCurves = function() TRUE,

    .ggColours = c(curve = "deepskyblue", info = "maroon1", se = "red1", rxx = "orange2"),

    .ggPalette = function(n) rep_len(as.character(grDevices::palette.colors(palette = "Tableau 10")), max(1L, n)),

    .ggTheme = function(legend = FALSE) {
      ggplot2::theme_classic() +
        ggplot2::theme(
          axis.line = ggplot2::element_line(arrow = grid::arrow(length = grid::unit(0.4, "cm"), type = "open")),
          axis.title = ggplot2::element_text(size = 16),
          text = ggplot2::element_text(colour = "black"),
          axis.text = ggplot2::element_text(size = 16, colour = "black"),
          plot.title = ggplot2::element_text(face = "bold", size = 16, hjust = 0),
          plot.title.position = "plot",
          plot.caption = ggplot2::element_text(size = 14, colour = "black", hjust = 1, margin = ggplot2::margin(t = 4)),
          plot.caption.position = "panel",
          legend.position = if (legend) "bottom" else "none",
          legend.title = ggplot2::element_text(size = 16),
          legend.text = ggplot2::element_text(size = 16),
          legend.background = ggplot2::element_rect(colour = "black", linewidth = 0.3),
          strip.text = ggplot2::element_text(size = 16, colour = "black", hjust = 0.5, vjust = 0.5, margin = ggplot2::margin(4, 4, 4, 4)),
          strip.background = ggplot2::element_rect(colour = "black", linewidth = 0.7),
          panel.spacing = grid::unit(1, "lines"))
    },

    .ggShade = function() {
      bounds <- private$.empiricalBounds(private$.plotModel())
      range <- private$.plotRange(draw = FALSE)
      if (is.null(bounds) || is.null(range))
        return(list())
      layers <- list()
      if (is.finite(bounds[1]) && bounds[1] > range[1])
        layers[[length(layers) + 1]] <- ggplot2::annotate("rect", xmin = -Inf, xmax = min(bounds[1], range[2]), ymin = -Inf, ymax = Inf,
                                                          fill = private$.shadeColor)
      if (is.finite(bounds[2]) && bounds[2] < range[2])
        layers[[length(layers) + 1]] <- ggplot2::annotate("rect", xmin = max(bounds[2], range[1]), xmax = Inf, ymin = -Inf, ymax = Inf,
                                                          fill = private$.shadeColor)
      layers
    },

    .ggLabels = list(
      prob = "jamirtP",
      score = "jamirtE",
      info = "jamirtI",
      test_info = "jamirtI",
      loss = "jamirtDI",
      se = "SE(\u03b8)",
      rxx = quote(italic(r)[italic(xx)])),

    .ggItemEnvelope = function(x, item, Theta, group = NULL) {
      level <- private$.ciLevel()
      tmpitem <- if (is.null(group)) x@ParObjects$pars[[item]] else x@ParObjects$pars[[group]]@ParObjects$pars[[item]]
      if (is.null(level) || length(tmpitem@SEpar) == 0 || length(x@vcov) == 0)
        return(NULL)
      alpha <- 1 - level / 100
      parnums <- as.numeric(do.call(rbind, strsplit(colnames(x@vcov), "\\."))[, 2])
      tmp <- tmpitem@parnum[tmpitem@est]
      constrain <- x@Model$constrain
      if (length(constrain))
        for (cc in constrain)
          if (any(tmp %in% cc)) tmp[tmp %in% cc] <- cc[1L]
      chosen <- parnums %in% tmp
      mu <- tmpitem@par[tmpitem@est]
      if (sum(chosen) != length(mu))
        return(NULL)
      sigma <- x@vcov[chosen, chosen, drop = FALSE]
      sigma <- (sigma + t(sigma)) / 2
      rmvnorm <- utils::getFromNamespace("mirt_rmvnorm", "mirt")
      dmvnorm <- utils::getFromNamespace("mirt_dmvnorm", "mirt")
      delta <- private$.withFixedSeed(rmvnorm(1000, mean = mu, sigma = sigma))
      dens <- dmvnorm(delta, mu, sigma)
      sorted <- sort(dens)
      lower <- sorted[floor(length(dens) * alpha / 2)]
      upper <- sorted[ceiling(length(dens) * (1 - alpha / 2))]
      delta <- delta[dens < upper & dens > lower, , drop = FALSE]
      if (nrow(delta) == 0)
        return(NULL)
      min_score <- x@Data$mins[item]
      out <- NULL
      for (r in seq_len(nrow(delta))) {
        tmpitem@par[tmpitem@est] <- delta[r, ]
        prob <- mirt::probtrace(tmpitem, Theta)
        if (any(!is.finite(prob)) || any(prob < 0) || any(abs(rowSums(prob) - 1) > 1e-6))
          next
        info <- mirt::iteminfo(tmpitem, Theta)
        score <- mirt::expected.item(tmpitem, Theta, min = min_score)
        if (is.null(out))
          out <- list(prob_lo = prob, prob_hi = prob, info_lo = info, info_hi = info, score_lo = score, score_hi = score)
        else
          out <- list(prob_lo = pmin(out$prob_lo, prob), prob_hi = pmax(out$prob_hi, prob),
                      info_lo = pmin(out$info_lo, info), info_hi = pmax(out$info_hi, info),
                      score_lo = pmin(out$score_lo, score), score_hi = pmax(out$score_hi, score))
      }
      out
    },

    .ggItemData = function(model, index, range, what, envelope = private$.envelopeModel(), egroup = NULL) {
      theta <- private$.thetaGrid(range, 200)
      Theta <- matrix(theta, ncol = 1)
      names <- colnames(model@Data$data)
      mins <- model@Data$mins
      nested <- private$.nested()
      poly <- private$.polytomousType()
      rows <- list()
      add <- function(i, y, lo = NA_real_, hi = NA_real_, category = NA_character_, kind = "total") {
        if (length(lo) == 0) lo <- NA_real_
        if (length(hi) == 0) hi <- NA_real_
        rows[[length(rows) + 1L]] <<- data.frame(item = names[i], number = i, theta = theta, category = category, kind = kind,
                                                 y = as.numeric(y), lo = as.numeric(lo), hi = as.numeric(hi), stringsAsFactors = FALSE)
      }
      for (i in index) {
        it <- mirt::extract.item(model, i)
        env <- if (!is.null(envelope) && !(nested && identical(what, "icc")))
          tryCatch(private$.ggItemEnvelope(envelope, i, Theta, egroup), error = function(e) NULL) else NULL
        if (identical(what, "icc")) {
          if (nested) {
            add(i, private$.correctProb(model, i, theta)[, 1])
          } else if (poly) {
            add(i, mirt::expected.item(it, Theta, min = mins[i]), env$score_lo, env$score_hi)
          } else {
            P <- mirt::probtrace(it, Theta)
            k <- ncol(P)
            add(i, P[, k], if (is.null(env)) NA else env$prob_lo[, k], if (is.null(env)) NA else env$prob_hi[, k])
          }
        } else if (identical(what, "ccc")) {
          P <- mirt::probtrace(it, Theta)
          for (k in seq_len(ncol(P)))
            add(i, P[, k], if (is.null(env)) NA else env$prob_lo[, k], if (is.null(env)) NA else env$prob_hi[, k],
                category = as.character(mins[i] + k - 1L))
        } else {
          add(i, mirt::iteminfo(it, Theta), env$info_lo, env$info_hi)
          if (private$.categoryInfo()) {
            cat_info <- tryCatch(as.matrix(mirt::iteminfo(it, Theta, total.info = FALSE)), error = function(e) NULL)
            if (!is.null(cat_info))
              for (k in seq_len(ncol(cat_info)))
                add(i, cat_info[, k], category = as.character(mins[i] + k - 1L), kind = "category")
          }
        }
      }
      d <- do.call(rbind, rows)
      d$item <- factor(d$item, levels = unique(names[index]))
      cats <- unique(d$category[!is.na(d$category)])
      if (length(cats)) {
        num <- suppressWarnings(as.numeric(cats))
        d$category <- factor(d$category, levels = if (anyNA(num)) cats else cats[order(num)])
      }
      d
    },

    .ggTestData = function(model, range) {
      theta <- private$.thetaGrid(range, 200)
      key <- paste(c(range, private$.ciLevel(), private$.seedValue(), is.null(private$.envelopeModel())), collapse = "|")
      if (!is.null(private$.ggTestCache) && identical(private$.ggTestCache$key, key))
        return(private$.ggTestCache$value)
      Theta <- matrix(theta, ncol = 1)
      J <- ncol(model@Data$data)
      extract_gp <- utils::getFromNamespace("ExtractGroupPars", "mirt")
      if (private$.nested())
        score <- rowSums(private$.correctProb(model, seq_len(J), theta))
      else
        score <- as.numeric(mirt::expected.test(model, Theta))
      info <- as.numeric(mirt::testinfo(model, Theta))
      variance <- extract_gp(model@ParObjects$pars[[J + 1L]])$gcov[1L, 1L]
      d <- data.frame(theta = theta, score = score, info = info, se = 1 / sqrt(info), rxx = info / (info + 1 / variance))
      d$score_lo <- d$score_hi <- d$info_lo <- d$info_hi <- d$se_lo <- d$se_hi <- d$rxx_lo <- d$rxx_hi <- NA_real_
      envelope <- private$.envelopeModel()
      level <- private$.ciLevel()
      if (!is.null(envelope) && !is.null(level) && !private$.nested()) {
        bounds <- tryCatch(private$.withFixedSeed(private$.ggTestEnvelope(envelope, Theta, level / 100)), error = function(e) NULL)
        if (!is.null(bounds)) {
          d$score_lo <- bounds$score[2, ]; d$score_hi <- bounds$score[1, ]
          d$info_lo <- bounds$info[2, ]; d$info_hi <- bounds$info[1, ]
          d$se_lo <- 1 / sqrt(bounds$info[1, ]); d$se_hi <- 1 / sqrt(bounds$info[2, ])
          d$rxx_lo <- bounds$rxx[2, ]; d$rxx_hi <- bounds$rxx[1, ]
        }
      }
      private$.ggTestCache <- list(key = key, value = d)
      d
    },
    .ggTestCache = NULL,

    .ggTestEnvelope = function(x, Theta, CI, MI = 500L) {
      impute <- utils::getFromNamespace("imputePars", "mirt")
      itemtrace_of <- utils::getFromNamespace("computeItemtrace", "mirt")
      extract_gp <- utils::getFromNamespace("ExtractGroupPars", "mirt")
      J <- ncol(x@Data$data)
      mins <- x@Data$mins
      covB <- x@vcov
      pre.ev <- eigen(covB)
      imputenums <- vapply(strsplit(colnames(covB), "\\."), function(z) as.numeric(z[2L]), 0)
      weights <- unlist(lapply(seq_len(J), function(i) 0:(x@Data$K[i] - 1L) + mins[i]))
      tmpx <- x
      CIscore <- CIinfo <- CIrxx <- matrix(0, MI, nrow(Theta))
      for (m in seq_len(MI)) {
        tries <- 0L
        repeat {
          tmp <- try(impute(pars = x@ParObjects$pars, pre.ev = pre.ev, imputenums = imputenums, constrain = x@Model$constrain),
                     silent = TRUE)
          tries <- tries + 1L
          if (!inherits(tmp, "try-error")) break
          if (tries > 50L) stop("the parameters could not be imputed")
        }
        tmpx@ParObjects$pars <- tmp
        trace <- itemtrace_of(tmp, Theta, x@Model$itemloc, CUSTOM.IND = x@Internals$CUSTOM.IND)
        CIscore[m, ] <- as.numeric(trace %*% weights)
        CIinfo[m, ] <- mirt::testinfo(tmpx, Theta)
        CIrxx[m, ] <- CIinfo[m, ] / (CIinfo[m, ] + 1 / extract_gp(tmp[[J + 1L]])$gcov[1L, 1L])
      }
      bounds <- function(v) {
        s <- sort(v); N <- length(s)
        c(s[ceiling(N * (1 - (1 - CI) / 2))], s[floor(N * (1 - CI) / 2)])
      }
      list(score = apply(CIscore, 2, bounds), info = apply(CIinfo, 2, bounds), rxx = apply(CIrxx, 2, bounds))
    },

    .ggMulti = function(model) inherits(model, "MultipleGroupClass"),

    .ggGroupCount = function() {
      group <- private$.ggOption("group")
      if (is.null(group) || !length(group)) return(1L)
      model <- tryCatch(private$.res()$modelState$state$model, error = function(e) NULL)
      if (inherits(model, "MultipleGroupClass")) return(length(model@Data$groupNames))
      g <- tryCatch(private$.groupRaw(), error = function(e) NULL)
      n <- if (is.factor(g)) nlevels(g) else 0L
      if (n >= 2L) n else 2L
    },

    .ggGroupColours = function(n, kind = "curve") {
      two <- list(curve = c("deepskyblue", "firebrick1"), info = c("maroon1", "darkorchid3"), rxx = c("orange2", "coral2"),
                  map = c("cornflowerblue", "indianred2"))
      if (n == 2L) return(two[[kind]])
      unname(switch(kind,
        curve = private$.ggPalette(n),
        info = rep_len(as.character(grDevices::palette.colors(palette = "Dark 2")), n),
        rxx = rep_len(as.character(grDevices::palette.colors(palette = "Set 1")), n),
        map = vapply(private$.ggPalette(n), function(colour) grDevices::colorRampPalette(c(colour, "white"))(5)[2], "")))
    },

    .ggFacetGroups = function() isTRUE(private$.ggOption("facet_groups")),
    .ggOption = function(name) tryCatch(self$options[[name]], error = function(e) NULL),
    .ggGroupLabeller = function(x) paste("Group", x),
    .ggCategoryLabeller = function(x) paste("Category", x),
    .ggShapes = function(n) rep_len(c(16, 15, 17, 18, 4, 8, 3, 1, 0, 2), max(1L, n)),

    .ggEnvelopeSource = function() {
      envelope <- private$.envelopeModel()
      if (is.null(envelope) && is.function(private$.envelopeModelSingle))
        envelope <- tryCatch(private$.envelopeModelSingle(), error = function(e) NULL)
      envelope
    },

    .ggItemDataGroups = function(model, index, range, what) {
      if (is.function(private$.formItemData)) return(private$.formItemData(model, index, range, what))
      gm <- private$.groupModels(model)
      envelope <- private$.ggEnvelopeSource()
      out <- lapply(seq_along(gm), function(g) {
        d <- private$.ggItemData(gm[[g]], index, range, what, envelope = envelope, egroup = g)
        d$group <- names(gm)[g]
        d
      })
      d <- do.call(rbind, out)
      d$group <- factor(d$group, levels = names(gm))
      d
    },

    .ggGroupItemFigure = function(model, what) {
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      index <- private$.plotIndices()
      d <- tryCatch(private$.ggItemDataGroups(model, index, range, what), error = function(e) NULL)
      if (is.null(d)) {
        private$.drawMessage("Not available", "The curves of the groups could not be computed for the selected model and items.")
        return(TRUE)
      }
      group_title <- if (is.function(private$.formTitle)) private$.formTitle() else "Group"
      theta_lab <- if (is.function(private$.formTheta)) private$.formTheta() else quote(theta)
      d$group <- droplevels(d$group)
      groups <- levels(d$group); G <- length(groups)
      facet_items <- length(index) > 1L && private$.facetItems()
      facet_groups <- private$.ggFacetGroups()
      facet_cats <- identical(what, "ccc") && isTRUE(self$options$facet_cats)
      several <- length(index) > 1L && !facet_items
      kind <- if (identical(what, "info")) "info" else "curve"
      main_colour <- private$.ggColours[[kind]]
      colour_by <- if (identical(what, "ccc")) { if (several && !facet_cats) "item" else "category" }
                   else if (!facet_groups && G > 1L) "group" else if (several) "item" else NULL
      linetype_by <- if (identical(what, "ccc")) { if (several && !facet_cats) "category" else NULL }
                     else if (identical(what, "info") && any(d$kind == "category")) "kind"
                     else if (identical(colour_by, "group") && several) "item" else NULL
      shapes <- identical(what, "ccc") && !facet_groups && G > 1L
      if (facet_cats || (identical(what, "ccc") && facet_items))
        d$category <- factor(paste("Category", d$category), levels = paste("Category", levels(d$category)))
      d$kind <- factor(d$kind, levels = c("total", "category"))
      d$grp <- paste(d$item, d$category, d$kind, d$group, sep = "\r")
      ribbon <- d[!is.na(d$lo) & !is.na(d$hi), , drop = FALSE]
      aes_line <- ggplot2::aes(x = theta, y = y, group = grp)
      aes_fill <- ggplot2::aes(x = theta, ymin = lo, ymax = hi, group = grp)
      if (!is.null(colour_by)) {
        aes_line$colour <- ggplot2::aes(colour = .data[[colour_by]])$colour
        aes_fill$fill <- ggplot2::aes(fill = .data[[colour_by]])$fill
      }
      if (!is.null(linetype_by)) aes_line$linetype <- ggplot2::aes(linetype = .data[[linetype_by]])$linetype
      fixed <- if (is.null(colour_by)) list(colour = main_colour) else list()
      p <- ggplot2::ggplot()
      if (nrow(ribbon) > 0)
        p <- p + do.call(ggplot2::geom_ribbon, c(list(data = ribbon, mapping = aes_fill, colour = NA, alpha = 0.25, inherit.aes = FALSE),
                                                  if (is.null(colour_by)) list(fill = main_colour) else list()))
      p <- p + do.call(ggplot2::geom_line, c(list(data = d, mapping = aes_line, inherit.aes = FALSE), fixed))
      if (shapes) {
        steps <- unique(d$theta)[seq(10, length(unique(d$theta)), by = 20)]
        pts <- d[d$theta %in% steps, , drop = FALSE]
        aes_pt <- ggplot2::aes(x = theta, y = y, shape = group)
        if (!is.null(colour_by)) aes_pt$colour <- ggplot2::aes(colour = .data[[colour_by]])$colour
        p <- p + do.call(ggplot2::geom_point, c(list(data = pts, mapping = aes_pt, size = 3, inherit.aes = FALSE,
                                                     show.legend = c(colour = FALSE, shape = TRUE)), fixed)) +
          ggplot2::scale_shape_manual(name = group_title, values = private$.ggShapes(G)) +
          ggplot2::guides(shape = ggplot2::guide_legend(override.aes = list(colour = "black"), order = 3))
      }
      if (!is.null(colour_by)) {
        values <- switch(colour_by, group = private$.ggGroupColours(G, kind), item = private$.ggPalette(length(index)),
                         category = private$.ggPalette(nlevels(d$category)))
        name <- switch(colour_by, group = group_title, item = "Item", category = "Answer category")
        p <- p + ggplot2::scale_colour_manual(name = name, values = values) +
          ggplot2::scale_fill_manual(name = name, values = values, guide = "none") +
          ggplot2::guides(colour = ggplot2::guide_legend(order = 1))
      }
      if (identical(linetype_by, "kind"))
        p <- p + ggplot2::scale_linetype_manual(values = c(total = "solid", category = "dotted"), guide = "none")
      else if (!is.null(linetype_by))
        p <- p + ggplot2::scale_linetype_manual(name = if (identical(linetype_by, "item")) "Item" else "Answer category",
                                                values = private$.ggLinetypes(nlevels(d[[linetype_by]]))) +
          ggplot2::guides(linetype = ggplot2::guide_legend(order = 2))
      group_lab <- ggplot2::as_labeller(private$.ggGroupLabeller)
      facet <- if (facet_items && facet_cats && facet_groups) ggplot2::facet_grid(item ~ group + category, labeller = ggplot2::labeller(group = group_lab))
               else if (facet_items && facet_cats) ggplot2::facet_grid(item ~ category)
               else if (facet_items && facet_groups) ggplot2::facet_grid(item ~ group, labeller = ggplot2::labeller(group = group_lab))
               else if (facet_cats && facet_groups) ggplot2::facet_grid(group ~ category, labeller = ggplot2::labeller(group = group_lab))
               else if (facet_items) ggplot2::facet_wrap(~ item, ncol = min(2L, length(index)))
               else if (facet_cats) ggplot2::facet_wrap(~ category, ncol = 2L)
               else if (facet_groups) ggplot2::facet_wrap(~ group, ncol = min(2L, G), labeller = group_lab)
               else NULL
      if (!is.null(facet)) p <- p + facet + private$.ggFacetBreaks()
      ylab <- switch(what, icc = if (private$.polytomousType() && !private$.nested()) private$.ggLabels$score else private$.ggLabels$prob,
                     ccc = private$.ggLabels$prob, info = private$.ggLabels$info)
      if (identical(ylab, private$.ggLabels$prob)) p <- p + ggplot2::coord_cartesian(ylim = c(0, 1))
      else if (identical(what, "icc")) p <- p + ggplot2::coord_cartesian(ylim = if (is.function(private$.formScoreLimits)) private$.formScoreLimits(index)
                                                                              else private$.scoreLimits(model, index))
      if (length(index) == 1L) p <- p + private$.ggItemName(as.character(d$item[1]))
      legend <- !is.null(colour_by) || shapes || (!is.null(linetype_by) && !identical(linetype_by, "kind"))
      private$.ggPrint(p + ggplot2::labs(x = theta_lab, y = ylab) + private$.ggTheme(legend = legend) +
                         ggplot2::theme(legend.box = "vertical"))
    },

    .ggTestDataGroups = function(model, range) {
      if (is.function(private$.formTestData)) return(private$.formTestData(model, range))
      key <- paste(c("groups", range, private$.ciLevel(), private$.seedValue()), collapse = "|")
      if (!is.null(private$.ggTestCache) && identical(private$.ggTestCache$key, key))
        return(private$.ggTestCache$value)
      theta <- private$.thetaGrid(range, 200)
      Theta <- matrix(theta, ncol = 1)
      gm <- private$.groupModels(model)
      extract_gp <- utils::getFromNamespace("ExtractGroupPars", "mirt")
      J <- ncol(model@Data$data)
      rows <- lapply(seq_along(gm), function(g) {
        m <- gm[[g]]
        score <- if (private$.nested()) rowSums(private$.correctProb(m, seq_len(J), theta)) else as.numeric(mirt::expected.test(m, Theta))
        info <- as.numeric(mirt::testinfo(m, Theta))
        variance <- tryCatch(extract_gp(m@ParObjects$pars[[J + 1L]])$gcov[1L, 1L], error = function(e) 1)
        data.frame(group = names(gm)[g], theta = theta, score = score, info = info, se = 1 / sqrt(info), rxx = info / (info + 1 / variance),
                   score_lo = NA_real_, score_hi = NA_real_, info_lo = NA_real_, info_hi = NA_real_, se_lo = NA_real_, se_hi = NA_real_,
                   rxx_lo = NA_real_, rxx_hi = NA_real_)
      })
      envelope <- private$.ggEnvelopeSource()
      level <- private$.ciLevel()
      if (!is.null(envelope) && !is.null(level) && !private$.nested()) {
        bounds <- tryCatch(private$.withFixedSeed(private$.ggTestEnvelopeGroups(envelope, Theta, level / 100)), error = function(e) NULL)
        if (!is.null(bounds))
          for (g in seq_along(rows)) {
            b <- bounds[[g]]
            rows[[g]]$score_lo <- b$score[2, ]; rows[[g]]$score_hi <- b$score[1, ]
            rows[[g]]$info_lo <- b$info[2, ]; rows[[g]]$info_hi <- b$info[1, ]
            rows[[g]]$se_lo <- 1 / sqrt(b$info[1, ]); rows[[g]]$se_hi <- 1 / sqrt(b$info[2, ])
            rows[[g]]$rxx_lo <- b$rxx[2, ]; rows[[g]]$rxx_hi <- b$rxx[1, ]
          }
      }
      d <- do.call(rbind, rows)
      d$group <- factor(d$group, levels = names(gm))
      private$.ggTestCache <- list(key = key, value = d)
      d
    },

    .ggTestEnvelopeGroups = function(x, Theta, CI, MI = 500L) {
      impute <- utils::getFromNamespace("imputePars2", "mirt")
      extract_gp <- utils::getFromNamespace("ExtractGroupPars", "mirt")
      covB <- x@vcov
      pre.ev <- eigen(covB)
      imputenums <- vapply(strsplit(colnames(covB), "\\."), function(z) as.integer(z[2L]), 1L)
      shortpars <- x@Internals$shortpars
      longpars <- do.call(c, lapply(x@ParObjects$pars, function(g) do.call(c, lapply(g@ParObjects$pars, function(p) p@par))))
      G <- length(x@ParObjects$pars)
      J <- ncol(x@Data$data)
      store <- lapply(seq_len(G), function(g) list(score = matrix(NA_real_, MI, nrow(Theta)), info = matrix(NA_real_, MI, nrow(Theta)),
                                                    rxx = matrix(NA_real_, MI, nrow(Theta))))
      for (m in seq_len(MI)) {
        mod <- tryCatch(impute(MGmod = x, pre.ev = pre.ev, imputenums = imputenums, shortpars = shortpars, longpars = longpars),
                        error = function(e) NULL)
        if (is.null(mod)) next
        for (g in seq_len(G)) {
          sg <- mirt::extract.group(mod, g)
          info <- as.numeric(mirt::testinfo(sg, Theta))
          store[[g]]$score[m, ] <- as.numeric(mirt::expected.test(sg, Theta))
          store[[g]]$info[m, ] <- info
          store[[g]]$rxx[m, ] <- info / (info + 1 / extract_gp(sg@ParObjects$pars[[J + 1L]])$gcov[1L, 1L])
        }
      }
      bounds <- function(v) {
        v <- v[is.finite(v)]
        if (length(v) < 10) return(c(NA_real_, NA_real_))
        s <- sort(v); N <- length(s)
        c(s[ceiling(N * (1 - (1 - CI) / 2))], s[max(1L, floor(N * (1 - CI) / 2))])
      }
      lapply(store, function(st) list(score = apply(st$score, 2, bounds), info = apply(st$info, 2, bounds), rxx = apply(st$rxx, 2, bounds)))
    },

    .ggGroupTestFigure = function(model, what) {
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      t <- tryCatch(private$.ggTestDataGroups(model, range), error = function(e) NULL)
      if (is.null(t)) {
        private$.drawMessage("Not available", "The curves of the groups could not be computed for the selected model.")
        return(TRUE)
      }
      group_title <- if (is.function(private$.formTitle)) private$.formTitle() else "Group"
      theta_lab <- if (is.function(private$.formTheta)) private$.formTheta() else quote(theta)
      groups <- levels(t$group); G <- length(groups)
      kind <- switch(what, score = "curve", info = "info", rxx = "rxx")
      colours <- private$.ggGroupColours(G, kind)
      d <- data.frame(item = paste("test", t$group), category = NA, kind = "total", group = t$group, theta = t$theta,
                      y = t[[what]], lo = t[[paste0(what, "_lo")]], hi = t[[paste0(what, "_hi")]])
      p <- private$.ggLines(ggplot2::ggplot(), d, colour = "group")
      ylab <- switch(what, score = private$.ggLabels$score, info = private$.ggLabels$test_info, rxx = private$.ggLabels$rxx)
      if (identical(what, "info") && isTRUE(self$options$tic_se)) {
        values <- c(t$info, t$info_hi)
        top_info <- max(values[is.finite(values)])
        se_cap <- 1 / sqrt(0.1 * max(t$info[is.finite(t$info)]))
        k <- if (is.finite(se_cap) && se_cap > 0) top_info / se_cap else 1
        s <- data.frame(item = paste("se", t$group), category = NA, kind = "se", group = t$group, theta = t$theta,
                        y = k * t$se, lo = k * t$se_lo, hi = k * t$se_hi)
        p <- private$.ggLines(p, s, colour = "group", linetype = "kind") +
          ggplot2::scale_linetype_manual(name = NULL, values = c(total = "solid", se = "dashed"),
                                         labels = c(total = "Information", se = "Standard error"), drop = FALSE) +
          ggplot2::geom_line(data = data.frame(theta = NA_real_, y = NA_real_, kind = factor("total", levels = c("total", "se"))),
                             ggplot2::aes(x = theta, y = y, linetype = kind), na.rm = TRUE) +
          ggplot2::scale_y_continuous(sec.axis = ggplot2::sec_axis(~ . / k, name = private$.ggLabels$se)) +
          ggplot2::coord_cartesian(ylim = c(0, top_info))
      }
      if (identical(what, "rxx")) p <- p + ggplot2::coord_cartesian(ylim = c(0, 1))
      if (identical(what, "score")) p <- p + ggplot2::coord_cartesian(ylim = if (is.function(private$.formScoreLimits)) private$.formScoreLimits() else private$.scoreLimits(model))
      p <- p + ggplot2::scale_colour_manual(name = group_title, values = colours) +
        ggplot2::scale_fill_manual(name = group_title, values = colours, guide = "none")
      private$.ggPrint(p + ggplot2::labs(x = theta_lab, y = ylab) + private$.ggTheme(legend = TRUE) + ggplot2::theme(legend.box = "vertical"))
    },

    .ggFacetWrap = function(n) list(ggplot2::facet_wrap(~ item, ncol = min(2L, n)), private$.ggFacetBreaks()),

    .ggFacetBreaks = function() ggplot2::scale_x_continuous(breaks = function(limits) pretty(limits, n = 3)),

    .ggLinetypes = function(n) rep_len(c("solid", "dotted", "dashed", "dotdash", "longdash", "twodash", "1343", "73", "2262", "12223242"), max(1L, n)),


    .ggCategoryCount = function() {
      items <- private$.asChr(self$options$items)
      index <- private$.plotIndices()
      model <- tryCatch(private$.plotModel(), error = function(e) NULL)
      if (!is.null(model)) {
        K <- model@Data$K[index[index <= length(model@Data$K)]]
        if (length(K)) return(max(2L, K))
      }
      counts <- vapply(items[index[index <= length(items)]], function(v) {
        x <- self$data[[v]]
        if (is.null(x)) 2L else length(unique(x[!is.na(x)]))
      }, integer(1))
      if (length(counts) == 0) 2L else max(2L, counts)
    },

    .ggItemName = function(name, force = FALSE) {
      if ((!isTRUE(self$options$item_label) && !isTRUE(force)) || length(name) != 1L)
        return(NULL)
      ggplot2::labs(caption = paste0("Item: ", name))
    },

    .ggItemTitle = function(single, several, index) {
      if (length(index) == 1L) sprintf("%s - Item %d", single, index) else several
    },

    .ggLines = function(p, d, colour = NULL, linetype = NULL, fixed = NULL) {
      d$grp <- paste(d$item, d$category, d$kind, sep = "\r")
      ribbon <- d[!is.na(d$lo) & !is.na(d$hi), , drop = FALSE]
      if (nrow(ribbon) > 0) {
        p <- p + if (is.null(colour))
          ggplot2::geom_ribbon(data = ribbon, ggplot2::aes(x = theta, ymin = lo, ymax = hi, group = grp), fill = fixed, colour = NA, alpha = 0.25,
                               inherit.aes = FALSE)
        else
          ggplot2::geom_ribbon(data = ribbon, ggplot2::aes(x = theta, ymin = lo, ymax = hi, group = grp, fill = .data[[colour]]), colour = NA,
                               alpha = 0.25, inherit.aes = FALSE)
      }
      aes_line <- ggplot2::aes(x = theta, y = y, group = grp)
      if (!is.null(colour)) aes_line$colour <- ggplot2::aes(colour = .data[[colour]])$colour
      if (!is.null(linetype)) aes_line$linetype <- ggplot2::aes(linetype = .data[[linetype]])$linetype
      p + if (is.null(colour)) ggplot2::geom_line(data = d, aes_line, colour = fixed, inherit.aes = FALSE)
          else ggplot2::geom_line(data = d, aes_line, inherit.aes = FALSE)
    },

    .ggScales = function(p, name, n) {
      values <- private$.ggPalette(n)
      p + ggplot2::scale_colour_manual(name = name, values = values) +
        ggplot2::scale_fill_manual(name = name, values = values, guide = "none")
    },

    .ggPrint = function(p) {
      for (layer in private$.ggShade())
        p <- p + layer
      private$.ggDraw(p)
    },

    .ggGlyphs = list(
      P = list(upm = 2048, adv = 1436, x = c(300,300,502,502,602,602,904,907,910,913,915.9,918.9,921.9,924.8,927.8,930.7,933.6,936.5,939.4,942.3,945.2,948.1,951,951,948.1,945.2,942.3,939.4,936.5,933.6,930.7,927.8,924.8,921.9,918.9,915.9,913,910,907,904,200,857,887.8,917.6,946.5,974.4,1001.4,1027.4,1052.5,1076.6,1099.8,1122,1143.3,1163.7,1183,1201.5,1219,1235.5,1251.1,1265.6,1279.2,1291.7,1303.3,1313.8,1323.3,1331.9,1339.4,1345.9,1351.5,1356,1359.5,1362,1363.5,1364,1363.5,1362,1359.5,1356,1351.5,1345.9,1339.4,1331.9,1323.3,1313.8,1303.3,1291.7,1279.2,1265.6,1251.1,1235.5,1219,1201.5,1183,1163.6,1143.2,1121.9,1099.6,1076.4,1052.2,1027,1000.9,973.8,945.8,916.8,886.9,856,602,602,200,1056,1056,1063.4,1070.8,1078,1085.1,1092,1098.9,1105.6,1112.2,1118.8,1125.1,1131.4,1137.6,1143.6,1149.5,1155.3,1161,1172.3,1182.8,1192.6,1201.7,1210,1217.7,1224.6,1230.8,1236.2,1240.9,1244.9,1248.2,1250.7,1252.5,1253.6,1254,1253.6,1252.6,1250.8,1248.2,1245,1241.1,1236.4,1231,1224.9,1218.1,1210.5,1202.2,1193.3,1183.6,1173.1,1162,1156.4,1150.7,1144.9,1138.9,1132.7,1126.5,1120.1,1113.5,1106.8,1100,1093,1085.9,1078.6,1071.2,1063.7,1056), y = c(1393,100,100,1393,1393,731,731,731,731,731.1,731.1,731.2,731.3,731.4,731.5,731.6,731.8,731.9,732.1,732.3,732.5,732.8,733,1391,1391.2,1391.5,1391.7,1391.9,1392.1,1392.2,1392.4,1392.5,1392.6,1392.7,1392.8,1392.9,1392.9,1393,1393,1393,1493,1493,1492.6,1491.3,1489.2,1486.2,1482.3,1477.6,1472,1465.6,1458.4,1450.2,1441.2,1431.4,1420.7,1409.2,1396.8,1383.5,1369.4,1354.5,1338.9,1322.4,1305.2,1287.1,1268.3,1248.6,1228.2,1207,1185,1162.2,1138.6,1114.2,1089,1063,1036.8,1011.4,986.8,963,940,917.9,896.5,876,856.3,837.4,819.3,802,785.5,769.9,755,741,727.8,715.5,704,693.3,683.5,674.6,666.5,659.2,652.9,647.3,642.6,638.8,635.8,633.7,632.4,632,632,0,0,1370,755,757.8,760.8,763.9,767.2,770.6,774.2,777.9,781.8,785.8,789.9,794.2,798.7,803.3,808,812.9,818,829,840.6,852.8,865.6,878.9,892.8,907.2,922.2,937.8,954,970.8,988.1,1005.9,1024.4,1043.4,1063,1082.5,1101.4,1119.7,1137.5,1154.7,1171.4,1187.5,1203,1218,1232.4,1246.2,1259.5,1272.2,1284.4,1296,1307,1312.1,1317,1321.7,1326.3,1330.8,1335.1,1339.2,1343.2,1347.1,1350.8,1354.4,1357.8,1361.1,1364.2,1367.2,1370), id = c(1,1,1,1,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4)),
      E = list(upm = 2048, adv = 1494, x = c(301,301,503,503,201,1345,1345,603,603,1314,1314,603,603,1363,1363,201), y = c(1393,100,100,1393,1493,1493,1393,1393,853,853,753,753,100,100,0,0), id = c(1,1,1,1,2,2,2,2,2,2,2,2,2,2,2,2)),
      I = list(upm = 2048, adv = 1467, x = c(41,40,38.9,37.9,36.8,35.6,34.4,33.2,32,30.8,29.8,29,28.2,27.7,27.3,27.1,27,27.9,30.7,35.4,41.9,50.2,60.5,72.6,86.5,101,114.8,127.8,140.1,151.7,162.5,172.6,182,367,374.5,381.6,388.2,394.4,400.1,405.3,410.1,414.5,418.7,423.2,427.9,432.9,438.1,443.5,449.1,455,468.9,482.6,496.2,509.5,522.7,535.6,548.4,561,563.8,566.6,569.4,572.2,575.1,578.1,581,584,587,590.1,593.3,596.5,599.8,603.1,606.5,610,615.5,620.9,626.4,631.8,637.1,642.4,647.7,653,658.4,664.1,670.1,676.4,683,689.8,697,704.5,712.3,720.3,728.6,737.2,746.1,755.3,764.8,774.5,784.5,794.9,805.6,816.6,828,839.7,851.7,864,739,708.6,679.5,651.6,625,599.6,575.5,552.6,531,510.1,489.4,468.8,448.5,428.3,408.4,388.6,369,363.4,357.9,352.7,347.6,342.8,338.2,333.7,329.5,325.6,322.2,319.2,316.6,314.5,312.9,311.7,311,304,296.6,288.8,280.5,271.8,262.6,253,243,232.8,222.6,212.4,202.2,192.1,182.1,172,162,152,148.5,145.4,142.9,140.8,139.1,137.9,137.2,137,152.7,174.8,203.3,238.2,279.6,327.3,381.5,442,464.5,487.4,510.8,534.6,558.9,583.7,608.9,634.5,660.8,688.1,716.3,745.4,775.4,806.3,838.2,871,1372,1375.5,1378.6,1381.1,1383.2,1384.9,1386.1,1386.8,1387,1386.1,1383.2,1378.6,1372,1363.6,1353.2,1341.1,1327,1312.3,1298.4,1285.1,1272.5,1260.6,1249.4,1238.8,1229,987,971.9,957.5,943.8,930.9,918.7,907.2,896.5,886.5,876.6,866.2,855.3,843.9,831.9,819.5,806.5,793,786.6,780.4,774.3,768.5,762.8,757.4,752.1,747,741.9,736.4,730.7,724.6,718.3,711.7,704.7,697.5,689.9,681.8,673.1,664,654.4,644.2,633.6,622.5,610.9,598.9,586.5,573.6,560.4,546.7,532.5,518,920,929.3,938.8,948.3,958,967.8,977.8,987.8,998,999.1,1000.4,1001.9,1003.6,1005.5,1007.7,1010,1012.5,1015,1017.2,1019,1020.6,1021.9,1022.9,1023.6,1024,1030.3,1037.1,1044.5,1052.4,1060.8,1069.8,1079.4,1089.5,1099.9,1110.2,1120.6,1130.9,1141.2,1151.5,1161.7,1172,1184,1187.3,1190.1,1192.5,1194.5,1196,1197.1,1197.8,1198,1192.2,1185,1176.2,1165.9,1154.1,1140.7,1125.9,1109.5,1092.1,1074,1055.3,1036,1016.1,995.5,974.3,952.5,930.6,909.1,888,867.4,847.1,827.3,808,789), y = c(0,0.5,1.1,1.8,2.5,3.3,4.1,5,6,7,8.1,9.3,10.5,11.8,13.1,14.5,16,24.3,32.6,40.9,49.2,57.6,66.1,74.5,83,91,98.1,104.3,109.5,113.8,117.1,119.5,121,121,121.3,122.2,123.6,125.6,128.2,131.4,135.2,139.5,144.5,150.2,156.5,163.6,171.4,179.9,189.1,199,223.6,250.9,280.8,313.5,348.8,386.9,427.6,471,479.7,489,498.7,508.9,519.6,530.7,542.4,554.5,567,579.6,592.4,605.4,618.5,631.8,645.3,659,681.1,702.9,724.4,745.6,766.5,787.2,807.5,827.5,847.5,867.8,888.2,909,930,951.2,972.8,994.5,1016.1,1037.3,1057.9,1078.1,1097.8,1117,1135.8,1154,1171.7,1188.8,1205.2,1221,1236.2,1250.8,1264.7,1278,1278,1277.9,1277.6,1277.2,1276.5,1275.7,1274.6,1273.4,1272,1270.2,1267.8,1264.8,1261.2,1257.1,1252.3,1247,1241,1237.8,1233.6,1228.4,1222.2,1215.1,1207.1,1198,1188,1178.1,1169.4,1162,1155.8,1150.7,1146.9,1144.4,1143,1134.4,1126.3,1118.5,1111.1,1104.1,1097.5,1091.3,1085.5,1080.2,1075.4,1071.2,1067.6,1064.6,1062.2,1060.3,1059,1059,1060.8,1062.8,1064.8,1067,1069.3,1071.8,1074.3,1077,1121.8,1163.6,1202.4,1238.2,1271.1,1301.1,1328,1352,1358.7,1364.8,1370.4,1375.4,1379.8,1383.6,1386.8,1389.5,1391.7,1393.7,1395.3,1396.6,1397.7,1398.4,1398.9,1399,1399,1397,1394.9,1392.9,1390.8,1388.6,1386.4,1384.2,1382,1374,1365.9,1357.7,1349.5,1341.2,1332.9,1324.5,1316,1308,1300.9,1294.7,1289.5,1285.2,1281.9,1279.5,1278,1278,1258.3,1237.2,1214.7,1190.8,1165.4,1138.7,1110.5,1081,1049.2,1014.4,976.5,935.5,891.5,844.4,794.2,741,713.8,687.8,663,639.2,616.7,595.3,575.1,556,537.4,518.7,499.7,480.6,461.4,441.9,422.3,402.5,382.7,363,343.5,324.1,304.9,285.8,266.8,248,229.6,211.9,195,178.8,163.2,148.4,134.4,121,121,121.2,121.8,122.7,124,125.7,127.8,130.2,133,133.6,135,137.2,140.1,143.8,148.3,153.5,159.5,165.5,170.7,175.2,178.9,181.8,184,185.4,186,193.9,201.5,208.9,216,222.9,229.5,235.9,242,247.7,252.8,257.2,261,264.2,266.8,268.7,270,270,267.7,265.4,263,260.5,258,255.4,252.7,250,232.5,215.3,198.6,182.2,166.3,150.8,135.7,121,106.9,93.7,81.2,69.6,58.9,48.9,39.8,31.5,24.1,17.7,12.3,7.9,4.4,2,0.5,0), id = c(1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1)),
      R = list(upm = 1000, adv = 818, x = c(698,695.6,692.9,689.9,686.6,683,679,674.6,669.9,664.8,659.2,653.3,647,640.2,632.9,625.2,617,610.3,603.4,596.3,589,581.5,573.9,566.2,558.4,550.5,542.6,534.7,526.9,519,511.2,503.6,496,493.4,490.8,488.1,485.5,482.9,480.3,477.7,475.1,472.6,470,467.4,464.9,462.4,459.9,457.4,455,537,543.5,550,556.4,562.8,569.1,575.3,581.5,587.8,593.9,600.1,606.2,612.4,618.5,624.7,630.8,637,640.4,643.8,647.3,650.7,654.1,657.5,660.8,664,667.1,670.2,673.1,675.8,678.4,680.8,683,685,688.9,692.3,695.2,697.7,699.8,701.4,702.7,703.5,704,704.1,703.8,703.3,702.4,701.2,699.7,698,772,773.7,775.2,776.4,777.3,777.8,778.1,778,777.5,776.7,775.4,773.8,771.7,769.2,766.3,762.9,759,755.7,752.1,748.3,744.2,739.9,735.5,730.9,726.1,721.2,716.2,711.1,706,700.8,695.5,690.3,685,676.4,667.9,659.5,651.1,642.7,634.4,626,617.6,609.2,600.8,592.2,583.6,574.9,566.1,557.1,548,553,545,475,462.3,449.2,435.5,421.5,407.1,392.5,377.7,362.8,347.7,332.7,317.7,302.9,288.2,273.8,259.7,246,238.9,232.1,225.4,218.9,212.6,206.6,200.9,195.5,190.4,185.7,181.3,177.4,173.8,170.8,168.1,166,165.1,164.3,163.7,163.1,162.7,162.4,162.3,162.4,162.6,163,163.6,164.5,165.5,166.8,168.3,170,170.8,171.6,172.4,173.2,174.2,175.1,176.2,177.2,178.4,179.6,181,182.4,183.9,185.5,187.2,189,191.1,193.1,195.2,197.2,199.3,201.3,203.4,205.4,207.4,209.4,211.4,213.3,215.3,217.2,219.1,221,222.9,224.7,226.5,228.2,229.9,231.6,233.1,234.6,236,237.4,238.6,239.7,240.7,241.6,242.4,243,243.5,243.9,244.1,244.3,244.4,244.4,244.3,244.2,244.1,244,243.9,243.8,243.8,243.8,243.9,244,244.2,244.4,244.6,244.8,245,245.2,245.5,245.8,246,246.4,246.7,247.1,247.5,248,248.5,249,250.1,251.6,253.4,255.5,257.9,260.5,263.3,266.4,269.6,273,276.5,280.1,283.8,287.5,291.2,295,305.2,315.5,325.9,336.4,347,357.6,368.4,379.2,390.2,401.1,412.2,423.2,434.4,445.6,456.8,468,375,372.9,370.7,368.4,366,363.5,360.8,358.1,355.2,352.3,349.2,346,342.7,339.2,335.6,331.9,328,325,321.9,318.7,315.5,312.2,308.7,305.2,301.5,297.7,293.7,289.6,285.2,280.7,276,271.1,266,260.7,255.4,250,244.6,239.2,233.7,228.1,222.5,216.9,211.2,205.4,199.6,193.8,187.9,182,176,173,170,167,164,161,158.1,155.3,152.5,149.8,147.3,144.8,142.5,140.4,138.4,136.6,135,134.1,133.2,132.4,131.6,130.8,130.1,129.4,128.8,128.1,127.5,126.9,126.3,125.7,125.1,124.6,124,123.4,122.8,122.2,121.5,120.9,120.2,119.4,118.6,117.8,117,116.1,115.1,114.2,113.2,112.1,111,110.1,109.1,108.1,107,106,104.8,103.7,102.5,101.3,100,98.6,97.2,95.8,94.2,92.7,91,89.1,87.2,85.3,83.4,81.4,79.5,77.6,75.6,73.7,71.8,69.9,68.1,66.3,64.5,62.7,61,59.2,57.4,55.7,54.1,52.6,51.1,49.8,48.5,47.3,46.3,45.3,44.4,43.6,43,42.4,42,41,40.4,40.1,40.1,40.4,40.9,41.6,42.6,43.8,45.2,46.7,48.3,50.1,52,54,56,59,62.2,65.6,69.3,73.2,77.3,81.6,86,90.6,95.3,100.1,104.9,109.9,114.9,119.9,125,136.2,147.4,158.5,169.6,180.6,191.5,202.4,213.1,223.8,234.4,244.9,255.4,265.7,275.9,286,296,302,307.8,313.6,319.2,324.7,330.2,335.5,340.6,345.7,350.6,355.4,360,364.5,368.8,373,377,382.5,387.8,392.8,397.6,402.3,406.8,411.1,415.4,419.5,423.5,427.5,431.4,435.3,439.2,443.1,447,485,524,525,526.2,527.6,529.2,530.9,532.7,534.7,536.9,539.1,541.5,544,546.6,549.3,552.2,555,558,560,562.1,564.4,566.9,569.5,572.2,575,578,581,584.2,587.4,590.6,593.9,597.3,600.6,604,608.1,612.2,616.3,620.3,624.3,628.3,632.2,636.1,640,643.8,647.6,651.4,655.1,658.8,662.4,666,670.8,675.3,679.7,684,688,691.9,695.7,699.4,702.9,706.4,709.8,713.1,716.4,719.6,722.8,726,712,710.3,708.7,707.1,705.5,703.9,702.2,700.6,698.9,697.1,695.3,693.3,691.3,689.2,686.9,684.5,682,680.3,678.5,676.7,674.9,673,671.1,669.2,667.2,665.3,663.3,661.3,659.2,657.2,655.1,653.1,651,648.7,646.5,644.2,642,639.7,637.6,635.4,633.4,631.4,629.5,627.8,626.1,624.6,623.2,622,621,615.2,609.8,604.8,600.2,595.9,592,588.3,585,582,579.2,576.6,574.3,572.2,570.3,568.6,567,551,559.3,567.8,576.5,585.2,594,602.9,611.8,620.6,629.5,638.2,646.9,655.5,663.9,672.1,680.2,688,696.2,704,711.3,718.3,724.8,730.9,736.7,742,747,751.6,755.8,759.7,763.3,766.5,769.4,772), y = c(515,505.8,496.6,487.3,478.2,469,460,451,442.2,433.6,425.2,417,409,401.3,393.8,386.7,380,374.7,369.8,365.2,360.9,356.9,353.3,350.1,347.1,344.5,342.3,340.4,338.8,337.6,336.7,336.2,336,336,336,336,336,336.1,336.2,336.3,336.4,336.5,336.7,337,337.3,337.6,338,338.5,339,655,655,654.9,654.9,654.8,654.6,654.4,654.1,653.8,653.3,652.9,652.3,651.6,650.9,650,649.1,648,647.2,646.4,645.6,644.7,643.7,642.7,641.5,640.2,638.9,637.4,635.7,633.9,632,629.8,627.5,625,619.4,613.6,607.6,601.3,594.9,588.3,581.5,574.5,567.4,560.2,552.8,545.4,537.9,530.3,522.7,515,526,533.9,541.8,549.7,557.6,565.5,573.2,580.9,588.5,595.9,603.2,610.3,617.1,623.8,630.1,636.2,642,646,649.7,653.1,656.2,659.1,661.7,664.2,666.4,668.4,670.2,671.9,673.4,674.7,675.9,677,678,679.4,680.7,681.8,682.8,683.6,684.4,685,685.5,685.9,686.3,686.5,686.7,686.9,686.9,687,687,708,712,684,682.7,681.2,679.3,677,674.3,671.1,667.4,663.1,658.3,652.8,646.6,639.7,632,623.6,614.2,604,598.1,592,585.7,579.2,572.5,565.6,558.6,551.5,544.2,536.8,529.3,521.6,513.8,506,498,490,486.3,482.6,479.1,475.5,472.1,468.7,465.4,462.1,458.9,455.8,452.7,449.6,446.7,443.7,440.8,438,436.7,435.4,434.2,433,431.9,430.8,429.8,428.9,428,427.3,426.6,426,425.6,425.3,425.1,425,425.1,425.3,425.7,426.2,426.8,427.6,428.4,429.4,430.4,431.5,432.7,433.9,435.1,436.4,437.7,439,440.7,442.5,444.3,446.1,448,449.9,451.8,453.8,455.7,457.7,459.7,461.8,463.8,465.9,467.9,470,472.2,474.5,476.7,478.8,481,483.2,485.3,487.5,489.7,491.8,494,496.2,498.3,500.5,502.8,505,507.1,509.2,511.3,513.4,515.5,517.6,519.8,521.9,524,526.1,528.1,530.2,532.2,534.2,536.1,538,542.1,546.2,550.2,554.2,558.2,562.1,565.9,569.6,573.3,576.9,580.3,583.7,587,590.1,593.1,596,603.7,610.7,617,622.6,627.6,632,635.8,639.1,641.9,644.3,646.1,647.6,648.7,649.4,649.9,650,287,278.9,270.8,262.7,254.6,246.5,238.4,230.2,222.1,214,205.9,197.9,189.8,181.8,173.8,165.9,158,152.4,146.8,141.3,135.8,130.4,125,119.7,114.5,109.4,104.4,99.5,94.7,90.1,85.6,81.2,77,72.8,68.8,65,61.4,58,54.9,52,49.4,47,45,43.2,41.7,40.5,39.7,39.2,39,39,39.1,39.2,39.3,39.6,39.9,40.3,40.9,41.6,42.4,43.3,44.5,45.8,47.3,49.1,51,52.2,53.4,54.8,56.2,57.6,59.2,60.8,62.4,64,65.7,67.4,69.1,70.9,72.6,74.3,76,77.7,79.4,81.1,82.7,84.4,86.1,87.7,89.4,91,92.6,94.2,95.8,97.4,99,100.5,102,103.1,104.2,105.2,106.1,107,107.8,108.6,109.2,109.9,110.4,110.9,111.3,111.6,111.8,112,112,112,111.8,111.6,111.3,110.9,110.4,109.8,109.1,108.4,107.6,106.7,105.7,104.6,103.5,102.3,101,99.5,97.8,96.1,94.3,92.5,90.6,88.6,86.6,84.6,82.5,80.5,78.4,76.3,74.2,72.1,70,66.1,62.4,58.7,55.1,51.7,48.3,45,41.8,38.6,35.5,32.5,29.5,26.6,23.7,20.8,18,14.6,11.6,8.8,6.4,4.2,2.4,0.8,-0.6,-1.8,-2.7,-3.5,-4.1,-4.5,-4.8,-5,-5,-4.7,-3.7,-2.1,0,2.8,6.1,10,14.4,19.3,24.6,30.5,36.8,43.5,50.6,58.1,66,70.8,75.8,81,86.3,91.8,97.4,103.2,109.1,115.1,121.2,127.4,133.6,139.9,146.3,152.6,159,168,177.1,186.2,195.4,204.6,213.8,223.1,232.4,241.7,251.1,260.5,270,279.4,288.9,298.4,308,304,83,77.8,72.6,67.6,62.6,57.6,52.8,48,43.2,38.6,34,29.5,25.1,20.7,16.4,12.2,8,5.9,4,2.3,0.8,-0.6,-1.7,-2.7,-3.5,-4.2,-4.7,-5.2,-5.5,-5.7,-5.9,-6,-6,-5.9,-5.4,-4.7,-3.7,-2.5,-1.1,0.5,2.4,4.4,6.5,8.9,11.3,13.8,16.5,19.2,22,26,29.9,34,38,42.2,46.4,50.6,55,59.5,64,68.7,73.5,78.4,83.4,88.6,94,106,103.3,100.6,98.1,95.7,93.4,91.2,89,86.9,84.8,82.7,80.6,78.6,76.5,74.4,72.2,70,68.7,67.4,66.1,64.9,63.7,62.5,61.4,60.4,59.4,58.6,57.8,57.2,56.7,56.3,56.1,56,56.1,56.2,56.5,56.9,57.4,58.1,58.8,59.6,60.6,61.6,62.8,64,65.4,66.8,68.4,70,78,86.2,94.6,103.3,112.1,121.1,130.3,139.6,149.1,158.8,168.5,178.4,188.4,198.5,208.7,219,318,320.1,322.6,325.4,328.7,332.3,336.2,340.4,344.9,349.6,354.7,359.9,365.4,371.1,376.9,382.9,389,395.9,403.2,410.7,418.6,426.7,435,443.5,452.2,461.1,470.2,479.3,488.6,497.9,507.2,516.6,526), id = c(1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2)),
      Ilm1d4d8 = list(upm = 1000, adv = 715, x = c(675,669.3,663,656.3,649.2,641.8,634.3,626.7,619.1,611.6,604.4,597.4,590.8,584.6,579.1,574.2,570,559.7,549.3,539,528.6,518.2,507.8,497.3,486.9,476.4,465.9,455.5,445,434.5,424,413.5,403,394.6,386.2,377.8,369.5,361.3,353.1,345,337,329.1,321.3,313.6,306,298.5,291.2,284,277,268.8,260.9,253.2,245.8,238.6,231.8,225.3,219.1,213.4,208,203.1,198.7,194.7,191.3,188.4,186,184.9,183.9,183,182.3,181.7,181.4,181.2,181.2,181.6,182.2,183.1,184.3,185.9,187.9,190.2,193,194.3,195.8,197.3,198.8,200.4,202.1,203.9,205.8,207.7,209.6,211.7,213.8,216,218.3,220.6,223,226.2,229.4,232.6,235.9,239.1,242.3,245.5,248.6,251.7,254.8,257.9,260.8,263.7,266.6,269.3,272,274.8,277.4,279.9,282.3,284.6,286.7,288.7,290.6,292.4,294,295.5,296.9,298.1,299.2,300.2,301,301.7,302.2,302.6,302.8,302.9,302.9,302.7,302.5,302.2,301.8,301.3,300.7,300.1,299.4,298.7,298,297.6,297.2,296.8,296.4,296.1,295.8,295.5,295.2,295.1,295,295.1,295.2,295.4,295.8,296.3,297,298.1,299.5,301.2,303.2,305.4,307.8,310.5,313.4,316.4,319.6,322.9,326.4,329.9,333.6,337.3,341,344.8,348.7,352.6,356.7,360.8,364.9,369.1,373.4,377.7,382,386.3,390.6,395,399.3,403.7,408,413.8,419.7,425.5,431.4,437.3,443.1,449,454.9,460.7,466.6,472.4,478.2,483.9,489.7,495.4,501,407,404.7,402.3,399.9,397.3,394.7,391.9,389,386,382.8,379.5,376,372.4,368.6,364.6,360.4,356,353,349.8,346.6,343.3,339.9,336.3,332.6,328.8,324.7,320.5,316.1,311.6,306.8,301.8,296.5,291,287,283,278.9,274.7,270.5,266.3,262,257.6,253.2,248.8,244.4,240,235.5,231,226.5,222,218.6,215.3,212,208.8,205.6,202.5,199.5,196.6,193.8,191.1,188.6,186.1,183.9,181.7,179.8,178,177.4,176.8,176.1,175.3,174.6,173.9,173.2,172.5,171.9,171.3,170.8,170.4,170.1,169.9,169.9,170,170,169.9,169.7,169.5,169.2,168.8,168.4,168,167.5,167,166.4,165.8,165.1,164.4,163.7,163,162,160.7,159.2,157.6,155.7,153.6,151.3,148.8,146,143.1,139.9,136.6,133,129.2,125.2,121,117.8,114.6,111.5,108.3,105.1,102,98.9,95.8,92.7,89.6,86.6,83.6,80.6,77.7,74.8,72,69.1,66.2,63.5,61,58.5,56.2,54,52,50.1,48.3,46.7,45.3,44,42.8,41.8,41,40.2,39.8,39.7,39.9,40.4,41.1,42.1,43.4,44.8,46.5,48.4,50.4,52.6,55,57.4,60,64.3,68.9,73.9,79.1,84.7,90.4,96.5,102.8,109.2,115.9,122.7,129.8,136.9,144.2,151.5,159,172.7,186.4,200,213.6,227.1,240.5,253.9,267.1,280.2,293.2,306,318.6,331,343.3,355.2,367,374.9,382.6,390,397.1,404,410.7,417.2,423.5,429.6,435.5,441.3,446.9,452.3,457.7,462.9,468,472.6,477.1,481.4,485.5,489.5,493.4,497.1,500.8,504.3,507.6,510.9,514.1,517.2,520.2,523.2,526,529.9,533.6,537.3,540.9,544.3,547.7,551,554.2,557.4,560.5,563.5,566.5,569.4,572.3,575.2,578,627,663), y = c(699,699.5,700,700.5,700.9,701.3,701.6,701.9,702.1,702.3,702.5,702.7,702.8,702.9,703,703,703,702.9,702.7,702.4,701.8,701.2,700.4,699.4,698.2,696.9,695.5,693.8,692,690,687.9,685.5,683,680.7,678.3,675.7,673,670.1,667.1,664,660.6,657.1,653.4,649.5,645.5,641.2,636.7,631.9,627,620.9,614.5,608,601.2,594.3,587.2,579.8,572.4,564.8,557,549.1,541.1,532.9,524.7,516.4,508,503.2,498.2,493.1,487.8,482.5,477.1,471.7,466.4,461.1,456,451,446.3,441.7,437.5,433.6,430,428.5,427.1,425.8,424.6,423.4,422.4,421.4,420.5,419.7,419,418.4,417.9,417.5,417.2,417.1,417,417.1,417.3,417.7,418.2,418.9,419.7,420.7,421.8,422.9,424.2,425.6,427.1,428.7,430.4,432.2,434,436.1,438.3,440.7,443.1,445.6,448.2,450.9,453.6,456.4,459.3,462.2,465.1,468,471,474,477,480,482.9,485.8,488.7,491.5,494.3,497,499.8,502.5,505.1,507.8,510.5,513.1,515.7,518.4,521,523.6,526.2,528.9,531.5,534.1,536.8,539.4,542,544.6,547.2,549.9,552.5,555.1,557.8,560.4,563,567.1,571.2,575.2,579.2,583.1,587,590.8,594.5,598.1,601.6,605,608.3,611.4,614.4,617.3,620,622.7,625.3,627.8,630.2,632.4,634.4,636.4,638.2,640,641.6,643.1,644.5,645.8,646.9,648,649,650.3,651.4,652.4,653.4,654.2,654.9,655.6,656.1,656.6,657,657.3,657.6,657.8,657.9,658,658,284,275,266,256.9,247.8,238.8,229.7,220.6,211.5,202.4,193.3,184.2,175.2,166.1,157,148,139,133.2,127.3,121.5,115.7,110,104.3,98.7,93.1,87.7,82.4,77.2,72.2,67.4,62.7,58.2,54,51.2,48.6,46,43.6,41.3,39.2,37.2,35.4,33.7,32.3,31,30,29.1,28.5,28.1,28,28.1,28.2,28.5,29,29.5,30.2,31,31.9,32.9,34.1,35.4,36.9,38.4,40.2,42,44,44.7,45.7,46.8,48.2,49.8,51.5,53.4,55.4,57.4,59.5,61.7,63.8,66,68,70.1,72,74.9,77.8,80.8,83.9,86.9,89.9,92.9,95.8,98.5,101.1,103.5,105.8,107.7,109.5,110.9,112,113.9,115.9,117.9,120,122,124,125.9,127.8,129.5,131,132.4,133.7,134.6,135.4,135.8,136,135.9,135.8,135.5,135.1,134.5,133.9,133.1,132.2,131.3,130.1,128.9,127.6,126.1,124.5,122.8,121,118.7,116.3,113.9,111.3,108.7,106,103.3,100.5,97.7,94.8,91.9,88.9,86,83,80,77,72.7,68.6,64.5,60.5,56.6,52.8,49,45.4,41.8,38.3,34.9,31.6,28.3,25.1,22,19,14.5,10.2,6.3,2.7,-0.7,-3.7,-6.4,-8.9,-11,-12.9,-14.5,-15.7,-16.7,-17.4,-17.9,-18,-17.6,-16.5,-14.7,-12.1,-9,-5.2,-0.8,4.1,9.6,15.5,22,28.8,36.1,43.7,51.7,60,65.9,72.1,78.4,85,91.7,98.6,105.6,112.8,120,127.4,134.9,142.4,150,157.6,165.3,173,180.1,187.3,194.6,201.8,209.1,216.5,223.9,231.2,238.7,246.1,253.6,261,268.5,276,283.5,291,301.7,312.4,323.1,333.8,344.4,355.1,365.8,376.5,387.2,397.9,408.6,419.2,429.9,440.6,451.3,462,658,675), id = c(1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1))),

    .ggGlyphKinds = list(jamirtP = c("P", "theta"), jamirtE = c("E", "theta"), jamirtI = c("I", "theta"), jamirtDI = c("Delta", "I", "theta"),
                         jamirtPb = c("P", "b"), jamirtR = c("R", "theta"), jamirtSDIF = c("sDIF", "theta"), jamirtSDTF = c("sDTF", "theta")),

    .ggGlyphLabel = function(tg) {
      gp0 <- tg$gp
      fontsize <- if (!is.null(gp0$fontsize)) gp0$fontsize else 16
      if (!is.null(gp0$cex)) fontsize <- fontsize * gp0$cex
      col <- if (!is.null(gp0$col)) gp0$col else "black"
      family <- if (!is.null(gp0$fontfamily)) gp0$fontfamily else ""
      gp <- grid::gpar(fontsize = fontsize, col = col, fontfamily = family, cex = 1)
      ref <- grid::textGrob("(\u03b8)", gp = gp)
      ascent <- grid::convertHeight(grid::ascentDetails(ref), "points", valueOnly = TRUE)
      descent <- grid::convertHeight(grid::descentDetails(ref), "points", valueOnly = TRUE)
      H <- ascent + descent
      base <- -H / 2 + descent
      pieces <- private$.ggGlyphKinds[[tg$label]]
      parts <- list(); x <- 0
      for (piece in pieces) {
        if (piece %in% names(private$.ggGlyphs)) {
          g <- private$.ggGlyphs[[piece]]
          k <- fontsize / g$upm
          parts[[length(parts) + 1L]] <- list(type = "glyph", g = g, k = k, x = x)
          x <- x + g$adv * k
        } else {
          texts <- switch(piece, theta = list(list("(\u03b8)", 1)), b = list(list("(", 1), list("b", 3), list(")", 1)),
                          sDIF = list(list("sDIF", 1)), sDTF = list(list("sDTF", 1)), list(list("\u0394", 1)))
          for (tx in texts) {
            gpt <- grid::gpar(fontsize = fontsize, col = col, fontfamily = family, fontface = tx[[2]], cex = 1)
            t <- grid::textGrob(tx[[1]], gp = gpt)
            w <- grid::convertWidth(grid::grobWidth(t), "points", valueOnly = TRUE)
            d <- grid::convertHeight(grid::descentDetails(t), "points", valueOnly = TRUE)
            parts[[length(parts) + 1L]] <- list(type = "text", label = tx[[1]], x = x, d = d, gp = gpt)
            x <- x + w + (if (tx[[2]] == 3) 0.6 else 0)
          }
        }
      }
      W <- x
      hjust <- if (is.null(tg$hjust)) 0.5 else as.numeric(tg$hjust)
      vjust <- if (is.null(tg$vjust)) 0.5 else as.numeric(tg$vjust)
      dx <- (0.5 - hjust) * W - W / 2
      dy <- (0.5 - vjust) * H
      kids <- lapply(parts, function(part) {
        if (identical(part$type, "glyph"))
          grid::pathGrob(x = grid::unit(dx + part$x + part$g$x * part$k, "points"), y = grid::unit(dy + base + part$g$y * part$k, "points"),
                         id = part$g$id, rule = "winding", gp = grid::gpar(fill = col, col = NA))
        else
          grid::textGrob(part$label, x = grid::unit(dx + part$x, "points"), y = grid::unit(dy + base, "points"), hjust = 0, vjust = 0,
                         gp = if (is.null(part$gp)) gp else part$gp)
      })
      rot <- if (is.null(tg$rot)) 0 else tg$rot
      grid::gTree(children = do.call(grid::gList, kids), name = tg$name,
                  vp = grid::viewport(x = tg$x, y = tg$y, width = grid::unit(0, "points"), height = grid::unit(0, "points"), angle = rot))
    },

    .ggSwap = function(g) {
      if (inherits(g, "text") && is.character(g$label) && length(g$label) == 1L && g$label %in% names(private$.ggGlyphKinds))
        return(private$.ggGlyphLabel(g))
      if (inherits(g, "gtable")) {
        g$grobs <- lapply(g$grobs, private$.ggSwap)
        return(g)
      }
      if (inherits(g, "gTree") && length(g$children)) {
        for (nm in names(g$children))
          g$children[[nm]] <- private$.ggSwap(g$children[[nm]])
      }
      g
    },

    .ggCubeSwap = function(g) {
      if (inherits(g, "ggcube_axis_furniture")) {
        swap <- private$.ggSwap
        private$.ggCubeMethod()
        w <- grid::gTree(children = grid::gList(g), cl = "jamirtCubeSwap")
        w$swap <- swap
        return(w)
      }
      if (inherits(g, "gtable")) {
        g$grobs <- lapply(g$grobs, private$.ggCubeSwap)
        return(g)
      }
      if (inherits(g, "gTree") && length(g$children))
        for (nm in names(g$children))
          g$children[[nm]] <- private$.ggCubeSwap(g$children[[nm]])
      g
    },

    .ggCubeMethod = function() {
      registerS3method("makeContent", "jamirtCubeSwap", function(x) {
        inner <- x$children[[1]]
        inner <- grid::makeContent(grid::makeContext(inner))
        axes <- tryCatch({
          info <- inner$panel_params$scale_info
          lx <- sort(info$x$limits); ly <- sort(info$y$limits); lz <- sort(info$z$limits)
          lim <- list(x = lx, y = ly, z = lz)
          proj <- function(m) {
            pr <- as.data.frame(inner$coord$transform(data.frame(x = m[, 1], y = m[, 2], z = m[, 3], group = seq_len(nrow(m)), PANEL = 1),
                                                      inner$panel_params))
            pr[order(pr$group), ]
          }
          fl <- expand.grid(i = 1:2, j = 1:2)
          floor <- proj(cbind(lx[fl$i], ly[fl$j], lz[1]))
          depthAt <- function(cond) mean(floor$depth[cond])
          yNear <- if (depthAt(fl$j == 1) <= depthAt(fl$j == 2)) 1L else 2L
          xNear <- if (depthAt(fl$i == 1) <= depthAt(fl$i == 2)) 1L else 2L
          left <- which.min(floor$x)
          axisEdges <- list(
            list(a = c(x = lx[1], y = ly[yNear], z = lz[1]), b = c(x = lx[2], y = ly[yNear], z = lz[1])),
            list(a = c(x = lx[xNear], y = ly[1], z = lz[1]), b = c(x = lx[xNear], y = ly[2], z = lz[1])),
            list(a = c(x = lx[fl$i[left]], y = ly[fl$j[left]], z = lz[1]), b = c(x = lx[fl$i[left]], y = ly[fl$j[left]], z = lz[2])))
          same <- function(e1, e2) (all(e1$a == e2$a) && all(e1$b == e2$b)) || (all(e1$a == e2$b) && all(e1$b == e2$a))
          isAxis <- function(ed) any(vapply(axisEdges, function(ax) same(ed, ax), TRUE))
          out <- list()
          faces <- inner$panel_params$visible_faces_bg
          edges <- list()
          for (f in faces) {
            v <- substr(f, 1, 1); at <- if (grepl("max$", f)) 2 else 1
            other <- setdiff(c("x", "y", "z"), v)
            for (o in other) {
              w <- setdiff(other, o)
              for (e in 1:2) {
                a <- list(); b <- list()
                a[[v]] <- lim[[v]][at]; b[[v]] <- lim[[v]][at]
                a[[w]] <- lim[[w]][e]; b[[w]] <- lim[[w]][e]
                a[[o]] <- lim[[o]][1]; b[[o]] <- lim[[o]][2]
                key <- paste(sort(c(paste(v, at), paste(w, e))), collapse = "|")
                edges[[paste(o, key)]] <- list(a = unlist(a)[c("x", "y", "z")], b = unlist(b)[c("x", "y", "z")])
              }
            }
          }
          ends <- do.call(rbind, lapply(edges, function(ed) if (isAxis(ed)) NULL else rbind(ed$a, ed$b)))
          if (!is.null(ends) && nrow(ends)) {
            pts <- proj(ends)
            i0 <- seq(1, nrow(pts), by = 2)
            out[[length(out) + 1]] <- grid::segmentsGrob(x0 = pts$x[i0], y0 = pts$y[i0], x1 = pts$x[i0 + 1], y1 = pts$y[i0 + 1],
                                                         default.units = "npc", gp = grid::gpar(col = "black", lwd = 0.9, lty = "54"),
                                                         name = "jamirt.edges")
          }
          for (k in seq_along(axisEdges)) {
            pr <- proj(rbind(axisEdges[[k]]$a, axisEdges[[k]]$b))
            out[[length(out) + 1]] <- grid::segmentsGrob(x0 = pr$x[1], y0 = pr$y[1], x1 = pr$x[2], y1 = pr$y[2], default.units = "npc",
                                                         arrow = grid::arrow(length = grid::unit(0.3, "cm"), type = "open"),
                                                         gp = grid::gpar(col = "black", lwd = 1.4), name = paste0("jamirt.axis.", k))
          }
          out
        }, error = function(e) list())
        class(inner) <- c("gTree", "grob", "gDesc")
        for (nm in names(inner$children)) {
          if (!identical(inner$children[[nm]]$name, "axis.titles.3d")) next
          tt <- inner$children[[nm]]
          for (k in names(tt$children)) {
            g <- tt$children[[k]]
            if (!inherits(g, "text") || is.null(g$rot)) next
            r <- ((g$rot + 180) %% 360) - 180
            if (r < -60 || r > 120) {
              g$rot <- ((r + 360) %% 360) - 180
              if (!is.null(g$hjust)) g$hjust <- 1 - g$hjust
              if (!is.null(g$vjust)) g$vjust <- 1 - g$vjust
              tt$children[[k]] <- g
            }
          }
          inner$children[[nm]] <- tt
        }
        inner <- x$swap(inner)
        grid::setChildren(x, do.call(grid::gList, c(list(inner), unname(axes))))
      }, envir = asNamespace("grid"))
    },

    .ggGrob = function(p) if (inherits(p, "patchwork")) patchwork::patchworkGrob(p) else ggplot2::ggplotGrob(p),

    .ggLegendNeed = function(g, device = NA) {
      if (is.null(g)) return(c(0, 0, Inf))
      inch <- function(u, f) tryCatch(f(u, "in", valueOnly = TRUE), error = function(e) rep(0, length(u)))
      width <- 0
      cell <- Inf
      widths <- inch(g$widths, grid::convertWidth)
      nulls <- tryCatch(ifelse(grid::unitType(g$widths) == "null", as.numeric(g$widths), 0), error = function(e) rep(0, length(widths)))
      for (i in grep("^guide-box", g$layout$name)) {
        box <- g$grobs[[i]]
        if (inherits(box, "zeroGrob") || is.null(box$widths)) next
        w <- sum(inch(box$widths, grid::convertWidth))
        if (w <= width) next
        width <- w
        cols <- g$layout$l[i]:g$layout$r[i]
        if (is.finite(device))
          cell <- sum(widths[cols]) + max(0, device - sum(widths)) * (if (sum(nulls) > 0) sum(nulls[cols]) / sum(nulls) else 0)
      }
      c(width, sum(inch(g$heights, grid::convertHeight)), cell)
    },

    .ggFitLegend = function(p) {
      g <- private$.ggGrob(p)
      if (!(inherits(p, "ggplot") || inherits(p, "patchwork")) || grDevices::dev.cur() == 1L) return(g)
      size <- tryCatch(grDevices::dev.size("in"), error = function(e) c(NA, NA))
      if (!all(is.finite(size))) return(g)
      fits <- function(q, height = TRUE) {
        need <- private$.ggLegendNeed(q, size[1])
        need[1] <= min(0.98 * size[1], need[3]) && (!height || need[2] <= 0.95 * size[2])
      }
      if (fits(g, height = FALSE)) return(g)
      add <- function(q, th) if (inherits(q, "patchwork")) q & th else q + th
      build <- function(q) tryCatch(private$.ggGrob(q), error = function(e) NULL)
      box <- ggplot2::theme(legend.box = "vertical", legend.spacing.y = ggplot2::unit(4, "pt"))
      for (th in list(box, box + ggplot2::theme(legend.location = "plot"))) {
        q <- build(add(p, th))
        if (!is.null(q) && fits(q)) return(q)
      }
      box <- box + ggplot2::theme(legend.location = "plot")
      s <- 1
      q <- build(add(p, box))
      for (k in 1:5) {
        if (is.null(q) || fits(q, height = FALSE) || s <= 0.6) break
        need <- private$.ggLegendNeed(q, size[1])
        s <- max(0.6, s * min(0.97, 0.97 * min(0.98 * size[1], need[3]) / need[1]))
        q <- build(add(p, box + ggplot2::theme(legend.title = ggplot2::element_text(size = 16 * s),
                                                legend.text = ggplot2::element_text(size = 16 * s),
                                                legend.key.size = ggplot2::unit(1.2 * s, "lines"))))
      }
      if (!is.null(q) && fits(q)) return(q)
      v <- build(add(p, box + ggplot2::theme(legend.direction = "vertical")))
      if (!is.null(v) && fits(v)) return(v)
      if (is.null(q)) g else q
    },

    .ggDraw = function(p) {
      g <- private$.ggFitLegend(p)
      g <- private$.ggSwap(g)
      g <- private$.ggCubeSwap(g)
      grid::grid.newpage()
      grid::grid.draw(g)
      TRUE
    },

    .scoreLimits = function(model, index = NULL) {
      if (private$.nested()) return(c(0, if (is.null(index)) ncol(model@Data$data) else 1))
      K <- as.numeric(mirt::extract.mirt(model, "K")); mins <- as.numeric(model@Data$mins)
      if (is.null(index)) c(sum(mins), sum(mins + K - 1)) else c(min(mins[index]), max(mins[index] + K[index] - 1))
    },

    .gg_icc = function(model) {
      if (private$.ggMulti(model)) return(private$.ggGroupItemFigure(model, "icc"))
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      index <- private$.plotIndices()
      d <- private$.ggItemData(model, index, range, "icc")
      ylab <- if (private$.polytomousType() && !private$.nested()) private$.ggLabels$score else private$.ggLabels$prob
      title <- private$.ggItemTitle("Item characteristic curve", "Item characteristic curves", index)
      p <- ggplot2::ggplot()
      several <- length(index) > 1L && !private$.facetItems()
      p <- if (several) private$.ggScales(private$.ggLines(p, d, colour = "item"), "Item", length(index))
           else private$.ggLines(p, d, fixed = private$.ggColours[["curve"]])
      if (length(index) > 1L && private$.facetItems())
        p <- p + private$.ggFacetWrap(length(index))
      p <- p + ggplot2::coord_cartesian(ylim = if (identical(ylab, private$.ggLabels$prob)) c(0, 1) else private$.scoreLimits(model, index))
      if (length(index) == 1L) p <- p + private$.ggItemName(colnames(model@Data$data)[index])
      private$.ggPrint(p + ggplot2::labs(x = quote(theta), y = ylab) + private$.ggTheme(legend = several))
    },

    .gg_ccc = function(model) {
      if (private$.ggMulti(model)) return(private$.ggGroupItemFigure(model, "ccc"))
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      index <- private$.plotIndices()
      d <- private$.ggItemData(model, index, range, "ccc")
      title <- private$.ggItemTitle("Category characteristic curves", "Category characteristic curves", index)
      ncat <- nlevels(d$category)
      p <- ggplot2::ggplot()
      legend <- TRUE
      by_category <- isTRUE(self$options$facet_cats)
      if (by_category && !(length(index) > 1L && private$.facetItems())) {
        d$category <- factor(paste("Category", d$category), levels = paste("Category", levels(d$category)))
        p <- (if (length(index) > 1L) private$.ggScales(private$.ggLines(p, d, colour = "item"), "Item", length(index))
              else private$.ggScales(private$.ggLines(p, d, colour = "category"), "Answer category", ncat)) +
          ggplot2::facet_wrap(~ category, ncol = min(2L, ncat)) + private$.ggFacetBreaks()
        legend <- length(index) > 1L
      } else if (length(index) > 1L && by_category) {
        d$category <- factor(paste("Category", d$category), levels = paste("Category", levels(d$category)))
        p <- private$.ggScales(private$.ggLines(p, d, colour = "category"), "Answer category", ncat) +
          ggplot2::facet_grid(item ~ category) + private$.ggFacetBreaks()
        legend <- FALSE
      } else if (length(index) > 1L && !private$.facetItems()) {
        p <- private$.ggScales(private$.ggLines(p, d, colour = "item", linetype = "category"), "Item", length(index)) +
          ggplot2::scale_linetype_manual(name = "Answer category", values = private$.ggLinetypes(nlevels(d$category))) +
          ggplot2::guides(colour = ggplot2::guide_legend(order = 1), linetype = ggplot2::guide_legend(order = 2))
      } else {
        p <- private$.ggScales(private$.ggLines(p, d, colour = "category"), "Answer category", ncat)
        if (length(index) > 1L)
          p <- p + private$.ggFacetWrap(length(index))
      }
      p <- p + ggplot2::coord_cartesian(ylim = c(0, 1))
      if (length(index) == 1L) p <- p + private$.ggItemName(colnames(model@Data$data)[index])
      private$.ggPrint(p + ggplot2::labs(x = quote(theta), y = private$.ggLabels$prob) +
                         private$.ggTheme(legend = legend) + ggplot2::theme(legend.box = "vertical"))
    },

    .gg_iic = function(model) {
      if (private$.ggMulti(model)) return(private$.ggGroupItemFigure(model, "info"))
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      index <- private$.plotIndices()
      d <- private$.ggItemData(model, index, range, "info")
      both <- any(d$kind == "category")
      title <- if (both) private$.ggItemTitle("Item and category information curves", "Item and category information curves", index)
               else private$.ggItemTitle("Item information curve", "Item information curves", index)
      d$kind <- factor(d$kind, levels = c("total", "category"))
      several <- length(index) > 1L && !private$.facetItems()
      p <- ggplot2::ggplot()
      p <- if (several) private$.ggScales(private$.ggLines(p, d, colour = "item", linetype = "kind"), "Item", length(index))
           else private$.ggLines(p, d, linetype = "kind", fixed = private$.ggColours[["info"]])
      p <- p + ggplot2::scale_linetype_manual(values = c(total = "solid", category = "dotted"), guide = "none")
      if (length(index) > 1L && private$.facetItems())
        p <- p + private$.ggFacetWrap(length(index))
      if (length(index) == 1L) p <- p + private$.ggItemName(colnames(model@Data$data)[index])
      private$.ggPrint(p + ggplot2::labs(x = quote(theta), y = private$.ggLabels$info) + private$.ggTheme(legend = several))
    },

    .gg_tcc = function(model) {
      if (private$.ggMulti(model)) return(private$.ggGroupTestFigure(model, "score"))
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      t <- private$.ggTestData(model, range)
      d <- data.frame(item = "test", category = NA, kind = "total", theta = t$theta, y = t$score, lo = t$score_lo, hi = t$score_hi)
      p <- private$.ggLines(ggplot2::ggplot(), d, fixed = private$.ggColours[["curve"]]) +
        ggplot2::coord_cartesian(ylim = private$.scoreLimits(model))
      private$.ggPrint(p + ggplot2::labs(x = quote(theta), y = private$.ggLabels$score) +
                         private$.ggTheme())
    },

    .gg_tic = function(model) {
      if (private$.ggMulti(model)) return(private$.ggGroupTestFigure(model, "info"))
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      t <- private$.ggTestData(model, range)
      with_se <- isTRUE(self$options$tic) && isTRUE(self$options$tic_se)
      d <- data.frame(item = "test", category = NA, kind = "total", theta = t$theta, y = t$info, lo = t$info_lo, hi = t$info_hi)
      p <- private$.ggLines(ggplot2::ggplot(), d, fixed = private$.ggColours[["info"]])
      title <- "Test information curve"
      if (with_se) {
        values <- c(t$info, t$info_hi)
        top_info <- max(values[is.finite(values)])
        se_cap <- 1 / sqrt(0.1 * max(t$info[is.finite(t$info)]))
        k <- if (is.finite(se_cap) && se_cap > 0) top_info / se_cap else 1
        s <- data.frame(item = "test", category = NA, kind = "se", theta = t$theta, y = k * t$se, lo = k * t$se_lo, hi = k * t$se_hi)
        p <- private$.ggLines(p, s, fixed = private$.ggColours[["se"]]) +
          ggplot2::scale_y_continuous(sec.axis = ggplot2::sec_axis(~ . / k, name = private$.ggLabels$se)) +
          ggplot2::coord_cartesian(ylim = c(0, top_info))
        title <- "Test information curve and standard error"
      }
      private$.ggPrint(p + ggplot2::labs(x = quote(theta), y = private$.ggLabels$test_info) + private$.ggTheme())
    },

    .gg_rxx = function(model) {
      if (private$.ggMulti(model)) return(private$.ggGroupTestFigure(model, "rxx"))
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      t <- private$.ggTestData(model, range)
      d <- data.frame(item = "test", category = NA, kind = "total", theta = t$theta, y = t$rxx, lo = t$rxx_lo, hi = t$rxx_hi)
      p <- private$.ggLines(ggplot2::ggplot(), d, fixed = private$.ggColours[["rxx"]]) + ggplot2::coord_cartesian(ylim = c(0, 1))
      private$.ggPrint(p + ggplot2::labs(x = quote(theta), y = private$.ggLabels$rxx) +
                         private$.ggTheme())
    },


    .ggOneBox = function() {
      ggplot2::theme(legend.background = ggplot2::element_blank(),
                     legend.box.background = ggplot2::element_rect(colour = "black", linewidth = 0.3),
                     legend.box = "vertical", legend.box.just = "left", legend.title.position = "top",
                     legend.spacing.x = grid::unit(4, "pt"), legend.box.margin = ggplot2::margin(2, 4, 2, 4))
    },

    .ggKeyErrorbar = function(data, params, size) {
      gp <- grid::gpar(col = ggplot2::alpha(if (is.null(data$colour)) "black" else data$colour, if (is.null(data$alpha) || is.na(data$alpha)) 1 else data$alpha),
                       lwd = (if (is.null(data$linewidth) || is.na(data$linewidth)) 0.3 else data$linewidth) * ggplot2::.pt, lineend = "butt")
      grid::gTree(children = grid::gList(
        grid::segmentsGrob(0.5, 0.15, 0.5, 0.85, gp = gp),
        grid::segmentsGrob(0.35, 0.15, 0.65, 0.15, gp = gp),
        grid::segmentsGrob(0.35, 0.85, 0.65, 0.85, gp = gp)))
    },

    .ggCiLabel = function() {
      level <- private$.ciLevel()
      if (is.null(level)) level <- 95
      sprintf("%s%% confidence interval", format(level))
    },

    .ggFitPoints = function(model, i) {
      tables <- tryCatch(do.call(mirt::itemfit, c(list(model, fit_stats = "X2", return.tables = TRUE, which.items = i,
                                                       group.bins = private$.bins(), mincell.X2 = 0), private$.densityArgs())),
                         error = function(e) NULL)
      if (is.null(tables) || !length(tables))
        return(NULL)
      level <- private$.ciLevel()
      if (is.null(level)) level <- 95
      alpha <- (1 - level / 100) / 2
      rows <- list()
      for (g in seq_along(tables)) {
        tab <- tables[[g]]
        if (is.null(tab) || !nrow(tab)) next
        theta <- suppressWarnings(as.numeric(sub("^theta = ", "", names(tables)[g])))
        O <- as.numeric(tab$Observed)
        N <- sum(O)
        if (!is.finite(theta) || N <= 0) next
        lower <- ifelse(O == 0, 0, stats::qbeta(alpha, O, N - O + 1))
        upper <- ifelse(O == N, 1, stats::qbeta(1 - alpha, O + 1, N - O))
        rows[[length(rows) + 1L]] <- data.frame(theta = theta, k = seq_along(O), n = N, p = O / N, lo = lower, hi = upper)
      }
      if (!length(rows)) NULL else do.call(rbind, rows)
    },

    .ggFitIndex = function() if (private$.fitItemsChosen()) private$.fitIndices() else 1L,

    .ggStack = function(plots, box = "horizontal") {
      if (length(plots) == 1L)
        return(private$.ggPrint(plots[[1]] + ggplot2::theme(legend.box = box)))
      shade <- private$.ggShade()
      plots <- lapply(plots, function(p) { for (layer in shade) p <- p + layer; p })
      private$.ggDraw(patchwork::wrap_plots(plots, ncol = 1) + patchwork::plot_layout(guides = "collect") +
                        patchwork::plot_annotation(theme = private$.ggTheme(legend = TRUE) + private$.ggOneBox() +
                                                     ggplot2::theme(legend.position = "bottom", legend.box = box)) &
                        ggplot2::theme(legend.position = "bottom", legend.box = box))
    },

    .gg_itemfit = function(model, index = private$.ggFitIndex(), collect = FALSE, group = NULL, colour = private$.ggColours[["curve"]],
                           palette = NULL) {
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      theta <- private$.thetaGrid(range, 200)
      Theta <- matrix(theta, ncol = 1)
      mins <- model@Data$mins
      plots <- list()
      problem <- NULL
      for (i in index) {
        pts <- private$.ggFitPoints(model, i)
        if (is.null(pts)) { problem <- "The groups of persons could not be made for this item."; next }
        P <- mirt::probtrace(mirt::extract.item(model, i), Theta)
        K <- ncol(P)
        curve_lab <- if (is.null(group)) "Item characteristic curve" else group
        if (K == 2L) {
          obs_lab <- "Proportion observed in data"
          curve <- data.frame(theta = theta, y = 100 * P[, 2])
          obs <- pts[pts$k == 2L, , drop = FALSE]
          obs$y <- 100 * obs$p; obs$ymin <- 100 * obs$lo; obs$ymax <- 100 * obs$hi
          ylab <- "Percentage"; legend <- "Probability"
        } else {
          obs_lab <- "Mean score observed in data"
          scores <- mins[i] + seq_len(K) - 1L
          curve <- data.frame(theta = theta, y = as.numeric(P %*% scores))
          obs <- do.call(rbind, lapply(split(pts, pts$theta), function(g) data.frame(theta = g$theta[1], y = sum(g$p * scores[g$k]))))
          ylab <- private$.ggLabels$score; legend <- "Score"
        }
        p <- if (is.null(group))
          ggplot2::ggplot() +
            ggplot2::geom_line(data = curve, ggplot2::aes(x = theta, y = y, colour = curve_lab)) +
            ggplot2::geom_point(data = obs, ggplot2::aes(x = theta, y = y, colour = obs_lab)) +
            ggplot2::scale_colour_manual(name = legend, values = stats::setNames(c(colour, "black"), c(curve_lab, obs_lab)),
                                         breaks = c(curve_lab, obs_lab)) +
            ggplot2::guides(colour = ggplot2::guide_legend(order = 1, nrow = 1,
                                                           override.aes = list(linetype = c("solid", "blank"), shape = c(NA, 19))))
        else
          ggplot2::ggplot() +
            ggplot2::geom_line(data = curve, ggplot2::aes(x = theta, y = y, colour = curve_lab)) +
            ggplot2::geom_point(data = obs, ggplot2::aes(x = theta, y = y, shape = obs_lab), colour = colour) +
            ggplot2::scale_colour_manual(name = "Group", values = palette, limits = names(palette)) +
            ggplot2::scale_shape_manual(name = NULL, values = stats::setNames(19, obs_lab)) +
            ggplot2::guides(colour = ggplot2::guide_legend(order = 1), shape = ggplot2::guide_legend(order = 2, override.aes = list(colour = "black")))
        if (K == 2L) {
          ci_lab <- private$.ggCiLabel()
          gaps <- diff(sort(unique(obs$theta)))
          width <- if (length(gaps)) 0.35 * stats::median(gaps) else 0.1
          p <- p + ggplot2::geom_errorbar(data = obs, ggplot2::aes(x = theta, ymin = ymin, ymax = ymax, linetype = ci_lab), colour = "black",
                                          linewidth = 0.3, width = width, key_glyph = private$.ggKeyErrorbar) +
            ggplot2::scale_linetype_manual(name = NULL, values = stats::setNames("solid", ci_lab)) +
            ggplot2::guides(linetype = ggplot2::guide_legend(order = 3)) +
            ggplot2::coord_cartesian(ylim = c(0, 100))
        }
        if (!is.null(group)) {
          for (l in seq_along(p$layers)) p$layers[[l]]$data$.group <- group
          p <- p + ggplot2::facet_wrap(~ .group, labeller = ggplot2::as_labeller(private$.ggGroupLabeller))
        }
        p <- p + private$.ggItemName(colnames(model@Data$data)[i], force = length(private$.ggFitIndex()) > 1L)
        plots[[length(plots) + 1L]] <- p + ggplot2::labs(x = quote(theta), y = ylab) +
          private$.ggTheme(legend = TRUE) + private$.ggOneBox()
      }
      if (collect) return(if (length(plots)) lapply(plots, function(p) p + ggplot2::theme(legend.box = "vertical")) else problem)
      if (!length(plots)) {
        private$.drawMessage("Not available", problem)
        return(TRUE)
      }
      private$.ggStack(plots, box = "vertical")
    },

    .gg_catfit = function(model, index = private$.ggFitIndex(), collect = FALSE, group = NULL, shapes = NULL) {
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      theta <- private$.thetaGrid(range, 200)
      Theta <- matrix(theta, ncol = 1)
      mins <- model@Data$mins
      facet <- isTRUE(self$options$catfit_facet)
      plots <- list()
      for (i in index) {
        pts <- private$.ggFitPoints(model, i)
        if (is.null(pts)) next
        P <- mirt::probtrace(mirt::extract.item(model, i), Theta)
        K <- ncol(P)
        labels <- as.character(mins[i] + seq_len(K) - 1L)
        curve <- data.frame(theta = rep(theta, K), y = as.numeric(P), category = factor(rep(labels, each = length(theta)), levels = labels))
        pts$category <- factor(labels[pts$k], levels = labels)
        curve_lab <- "Category characteristic curve"; obs_lab <- "Proportion observed in data"; ci_lab <- private$.ggCiLabel()
        obs_key <- if (is.null(group)) obs_lab else group
        gaps <- diff(sort(unique(pts$theta)))
        width <- if (length(gaps)) 0.35 * stats::median(gaps) else 0.1
        p <- ggplot2::ggplot() +
          ggplot2::geom_line(data = curve, ggplot2::aes(x = theta, y = y, colour = category, linewidth = curve_lab)) +
          ggplot2::geom_errorbar(data = pts, ggplot2::aes(x = theta, ymin = lo, ymax = hi, colour = category, linetype = ci_lab),
                                 linewidth = 0.3, width = width, key_glyph = private$.ggKeyErrorbar,
                                 show.legend = c(colour = FALSE, linetype = TRUE)) +
          ggplot2::geom_point(data = pts, ggplot2::aes(x = theta, y = p, colour = category, shape = obs_key), size = if (is.null(group)) 1.3 else 2,
                              show.legend = c(colour = FALSE, shape = TRUE)) +
          ggplot2::scale_colour_manual(name = "Answer category", values = private$.ggPalette(K)) +
          ggplot2::scale_linewidth_manual(name = "Probability", values = stats::setNames(0.5, curve_lab)) +
          (if (is.null(group)) ggplot2::scale_shape_manual(name = NULL, values = stats::setNames(19, obs_lab))
           else ggplot2::scale_shape_manual(name = obs_lab, values = shapes, limits = names(shapes))) +
          ggplot2::scale_linetype_manual(name = NULL, values = stats::setNames("solid", ci_lab)) +
          ggplot2::guides(colour = ggplot2::guide_legend(order = 1, override.aes = list(linewidth = 0.5)),
                          linewidth = ggplot2::guide_legend(order = 2, override.aes = list(colour = "black")),
                          shape = ggplot2::guide_legend(order = 3, override.aes = list(colour = "black", size = 2)),
                          linetype = ggplot2::guide_legend(order = 4, override.aes = list(colour = "black"))) +
          ggplot2::coord_cartesian(ylim = c(0, 1))
        if (!is.null(group))
          for (l in seq_along(p$layers)) p$layers[[l]]$data$.group <- group
        if (facet && !is.null(group))
          p <- p + ggplot2::facet_grid(.group ~ category, labeller = ggplot2::labeller(.group = ggplot2::as_labeller(private$.ggGroupLabeller),
                                                                                       category = ggplot2::as_labeller(private$.ggCategoryLabeller))) +
            private$.ggFacetBreaks()
        else if (facet)
          p <- p + ggplot2::facet_wrap(~ category, labeller = ggplot2::as_labeller(function(x) paste("Category", x))) + private$.ggFacetBreaks()
        else if (!is.null(group))
          p <- p + ggplot2::facet_wrap(~ .group, labeller = ggplot2::as_labeller(private$.ggGroupLabeller))
        p <- p + private$.ggItemName(colnames(model@Data$data)[i], force = length(private$.ggFitIndex()) > 1L)
        plots[[length(plots) + 1L]] <- p + ggplot2::labs(x = quote(theta), y = private$.ggLabels$prob) +
          private$.ggTheme(legend = TRUE) + private$.ggOneBox()
      }
      if (collect) return(lapply(plots, function(p) p + ggplot2::theme(legend.box = "vertical")))
      if (!length(plots)) {
        private$.drawMessage("Not available", "The category fit plot could not be drawn for the selected model and items.")
        return(TRUE)
      }
      private$.ggStack(plots)
    },

    .gg_testfitcurve = function(model) {
      if (!is.null(private$.knownThetaVar())) {
        private$.drawMessage("Not available", "The latent trait is not estimated when fixed ability estimates are used.")
        return(TRUE)
      }
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      n_items <- ncol(model@Data$data)
      theta <- private$.thetaGrid(range, 200)
      expected <- tryCatch(
        if (private$.nested()) rowSums(private$.correctProb(model, seq_len(n_items), theta))
        else as.numeric(mirt::expected.test(model, matrix(theta, ncol = 1))),
        error = function(e) NULL)
      observed <- tryCatch(private$.observedTotals(model), error = function(e) NULL)
      if (is.null(expected) || is.null(observed)) {
        private$.drawMessage("Not available",
                             if (is.null(expected)) "The expected total score could not be computed for the selected model and data."
                             else sprintf(paste0("The observed total scores could not be computed: there are too few persons with an ",
                                                 "estimate of the latent trait for %d bins (each needs at least two persons)."), private$.bins()))
        return(TRUE)
      }
      labs2 <- c("Test characteristic curve", "Observed data")
      p <- ggplot2::ggplot() +
        ggplot2::geom_line(data = data.frame(theta = theta, y = expected), ggplot2::aes(x = theta, y = y, colour = labs2[1])) +
        ggplot2::geom_point(data = data.frame(theta = observed$theta, y = observed$score), ggplot2::aes(x = theta, y = y, colour = labs2[2])) +
        ggplot2::scale_colour_manual(name = "Test score", values = stats::setNames(c(private$.ggColours[["curve"]], "black"), labs2), breaks = labs2) +
        ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(linetype = c("solid", "blank"), shape = c(NA, 19)))) +
        ggplot2::coord_cartesian(ylim = c(observed$floor[1], observed$top[1]))
      private$.ggPrint(p + ggplot2::labs(x = quote(theta), y = private$.ggLabels$score) + private$.ggTheme(legend = TRUE))
    },

    .gg_testfit = function(model) {
      fs <- tryCatch(do.call(mirt::fscores, c(list(model, method = "EAPsum", full.scores = FALSE, na.rm = TRUE, verbose = FALSE),
                                              private$.densityArgs())), error = function(e) NULL)
      first <- if (is.data.frame(fs) || is.null(fs)) fs else fs[[1]]
      if (is.null(first) || !all(c("Sum.Scores", "observed", "expected") %in% names(first))) {
        private$.drawMessage("Not available", "The expected test score distribution could not be computed for the selected model and data.")
        return(TRUE)
      }
      one <- function(fs, group = NULL) {
        score <- as.numeric(fs$Sum.Scores)
        obs <- as.numeric(fs$observed); expd <- as.numeric(fs$expected)
        d <- rbind(data.frame(score = score, w = expd / sum(expd), series = "Expected"),
                   data.frame(score = score, w = obs / sum(obs), series = "Observed"))
        d$series <- factor(d$series, levels = c("Expected", "Observed"))
        d$group <- if (is.null(group)) "" else group
        d$obs <- c(rep(0, length(score)), obs)
        d
      }
      groups <- if (is.data.frame(fs)) NULL else names(fs)
      d <- if (is.null(groups)) one(fs) else do.call(rbind, lapply(groups, function(g) one(fs[[g]], g)))
      if (!is.null(groups)) d$group <- factor(d$group, levels = groups)
      bw <- tryCatch(stats::bw.nrd0(rep(d$score, round(d$obs))), error = function(e) NA_real_)
      if (!is.finite(bw) || bw <= 0) bw <- 1
      colours <- c(Expected = "cornflowerblue", Observed = "goldenrod2")
      p <- ggplot2::ggplot(d, ggplot2::aes(x = score, weight = w, fill = series, colour = series)) +
        ggplot2::geom_density(alpha = 0.25, bw = bw) +
        ggplot2::scale_fill_manual(name = "Test score distribution", values = colours) +
        ggplot2::scale_colour_manual(name = "Test score distribution", values = colours)
      if (!is.null(groups)) {
        p <- p + ggplot2::facet_wrap(~ group, ncol = 1, labeller = ggplot2::as_labeller(private$.ggGroupLabeller)) + private$.ggFacetBreaks()
      }
      print(p + ggplot2::labs(x = "Test score", y = "Probability density") + private$.ggTheme(legend = TRUE))
      TRUE
    },

    .occTypes = c("graded", "grsm", "gpcmIRT", "pcm", "rsm"),
    .occCumulative = c("graded", "grsm"),
    .sccTypes = c("ggum", "gum"),
    .pidTypes = c("ideal", "ggum", "gum", "ghcm", "hcm"),

    .gg_occ = function(model) {
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      index <- private$.plotIndices()
      theta <- private$.thetaGrid(range, 200)
      Theta <- matrix(theta, ncol = 1)
      names <- colnames(model@Data$data)
      mins <- model@Data$mins
      cumulative <- private$.type() %in% private$.occCumulative
      rows <- list()
      for (i in index) {
        P <- mirt::probtrace(mirt::extract.item(model, i), Theta)
        K <- ncol(P)
        if (K < 2) next
        for (k in 2:K) {
          value <- mins[i] + k - 1L
          if (cumulative) {
            lab <- if (k < K) sprintf("%d or above", value) else as.character(value)
            y <- rowSums(P[, k:K, drop = FALSE])
          } else {
            lab <- sprintf("%d rather than %d", value, value - 1L)
            y <- P[, k] / (P[, k - 1L] + P[, k])
          }
          rows[[length(rows) + 1L]] <- data.frame(item = names[i], theta = theta, y = y, category = lab, kind = "total",
                                                  lo = NA_real_, hi = NA_real_, rank = k)
        }
      }
      d <- do.call(rbind, rows)
      d$item <- factor(d$item, levels = unique(names[index]))
      first <- !duplicated(d$category)
      levs <- d$category[first][order(d$rank[first])]
      ranks <- d$rank[first][order(d$rank[first])]
      d$category <- factor(d$category, levels = levs)
      colours <- stats::setNames(private$.ggPalette(max(ranks))[ranks], levs)
      p <- ggplot2::ggplot()
      if (length(index) > 1L && !private$.facetItems()) {
        p <- private$.ggScales(private$.ggLines(p, d, colour = "item", linetype = "category"), "Item", length(index)) +
          ggplot2::scale_linetype_manual(name = "Categories", values = private$.ggLinetypes(nlevels(d$category))) +
          ggplot2::guides(colour = ggplot2::guide_legend(order = 1), linetype = ggplot2::guide_legend(order = 2))
      } else {
        p <- private$.ggLines(p, d, colour = "category") +
          ggplot2::scale_colour_manual(name = "Categories", values = colours) +
          ggplot2::scale_fill_manual(name = "Categories", values = colours, guide = "none")
        if (length(index) > 1L)
          p <- p + private$.ggFacetWrap(length(index))
      }
      if (length(index) == 1L) p <- p + private$.ggItemName(names[index])
      private$.ggPrint(p + ggplot2::coord_cartesian(ylim = c(0, 1)) + ggplot2::labs(x = quote(theta), y = private$.ggLabels$prob) +
                         private$.ggTheme(legend = TRUE) + ggplot2::theme(legend.box = "vertical"))
    },

    .sccCurves = function(item, theta) {
      par <- item@par
      a <- par[1]; b <- par[2]; tau <- c(0, par[-(1:2)])
      K <- length(tau); M <- 2 * K - 1
      cum <- cumsum(tau)
      below <- sapply(0:(K - 1), function(x) exp(a * (x * (theta - b) + cum[x + 1])))
      above <- sapply(0:(K - 1), function(x) exp(a * ((M - x) * (theta - b) + cum[x + 1])))
      below <- matrix(below, nrow = length(theta)); above <- matrix(above, nrow = length(theta))
      total <- rowSums(below + above)
      list(below = below / total, above = above / total)
    },

    .ggKeyDirection = function(data, params, size) {
      down <- identical(as.character(data$linetype), "22")
      gp <- grid::gpar(col = if (is.null(data$colour) || is.na(data$colour)) "black" else data$colour,
                       lwd = 0.5 * ggplot2::.pt, lineend = "butt", linejoin = "mitre")
      heads <- lapply(c(0.3, 0.7), function(x) {
        dx <- if (down) 0.1 else -0.1
        grid::linesGrob(c(x + dx, x, x + dx), c(0.15, 0.5, 0.85), gp = gp)
      })
      grid::gTree(children = do.call(grid::gList, c(list(grid::segmentsGrob(0.05, 0.5, 0.95, 0.5, gp = gp)), heads)))
    },

    .gg_scc = function(model) {
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      index <- private$.plotIndices()
      theta <- private$.thetaGrid(range, 200)
      names <- colnames(model@Data$data)
      mins <- model@Data$mins
      rows <- list()
      for (i in index) {
        s <- private$.sccCurves(mirt::extract.item(model, i), theta)
        K <- ncol(s$below)
        cats <- if (K == 2L) K else seq_len(K)
        for (k in cats)
          for (dir in c("Above", "Below"))
            rows[[length(rows) + 1L]] <- data.frame(item = names[i], theta = theta, y = if (dir == "Above") s$above[, k] else s$below[, k],
                                                    category = as.character(mins[i] + k - 1L), direction = dir)
      }
      d <- do.call(rbind, rows)
      d$item <- factor(d$item, levels = unique(names[index]))
      num <- suppressWarnings(as.numeric(unique(d$category)))
      d$category <- factor(d$category, levels = unique(d$category)[order(num)])
      d$direction <- factor(d$direction, levels = c("Above", "Below"))
      d <- d[order(d$item, d$category, d$direction, ifelse(d$direction == "Above", d$theta, -d$theta)), ]
      d$grp <- interaction(d$item, d$category, d$direction, drop = TRUE)
      dich <- all(vapply(index, function(i) model@Data$K[i] == 2L, TRUE))
      several <- length(index) > 1L && !private$.facetItems()
      colour_by <- if (several) "item" else if (dich) NULL else "category"
      by_direction <- isTRUE(self$options$scc_facet)
      arrows <- !by_direction && requireNamespace("ggarrow", quietly = TRUE)
      aes_main <- if (is.null(colour_by)) ggplot2::aes(x = theta, y = y, group = grp) else ggplot2::aes(x = theta, y = y, group = grp, colour = .data[[colour_by]])
      fixed <- if (is.null(colour_by)) list(colour = "cornflowerblue") else list()
      aes_fallback <- aes_main
      aes_fallback$linetype <- ggplot2::aes(linetype = direction)$linetype
      layer <- NULL
      if (by_direction) {
        layer <- do.call(ggplot2::geom_path, c(list(data = d, mapping = aes_main, show.legend = FALSE), fixed))
      } else {
        if (arrows)
          layer <- tryCatch(do.call(ggarrow::geom_arrow, c(list(data = d, mapping = aes_main, arrow_head = NULL, arrow_mid = "head_wings",
                                                        mid_place = seq(0.1, 0.9, by = 0.2), length_mid = 10, linewidth = 0.5, show.legend = FALSE), fixed)),
                   error = function(e) NULL)
        if (is.null(layer))
          layer <- do.call(ggplot2::geom_path, c(list(data = d, mapping = aes_fallback, show.legend = FALSE), fixed))
      }
      p <- ggplot2::ggplot() + layer
      if (!by_direction) {
        key <- data.frame(theta = NA_real_, y = NA_real_, direction = factor(c("Above", "Below"), levels = c("Above", "Below")))
        p <- p + ggplot2::geom_path(data = key, ggplot2::aes(x = theta, y = y, linetype = direction), na.rm = TRUE, key_glyph = private$.ggKeyDirection) +
          ggplot2::scale_linetype_manual(name = "Agreement direction", values = c(Above = "solid", Below = "22"), drop = FALSE)
      }
      if (!is.null(colour_by)) {
        n <- if (several) length(index) else nlevels(d$category)
        p <- p + ggplot2::geom_path(data = d[0, ], ggplot2::aes(x = theta, y = y, colour = .data[[colour_by]])) +
          ggplot2::scale_colour_manual(name = if (several) "Item" else "Answer category", values = private$.ggPalette(n), drop = FALSE) +
          ggplot2::guides(colour = ggplot2::guide_legend(order = 1, override.aes = list(linewidth = 0.8)), linetype = ggplot2::guide_legend(order = 2))
      }
      direction_label <- function(x) paste("Agreement direction:", x)
      category_label <- function(x) paste("Category", x)
      facet_items <- length(index) > 1L && private$.facetItems()
      if (by_direction) {
        p <- p + private$.ggFacetBreaks() + (
          if (facet_items) ggplot2::facet_grid(item ~ direction, labeller = ggplot2::labeller(direction = direction_label))
          else if (several && !dich) ggplot2::facet_grid(category ~ direction, labeller = ggplot2::labeller(direction = direction_label, category = category_label))
          else ggplot2::facet_wrap(~ direction, labeller = ggplot2::labeller(direction = direction_label)))
      } else if (facet_items) {
        p <- p + private$.ggFacetWrap(length(index))
      } else if (several && !dich) {
        p <- p + ggplot2::facet_wrap(~ category, labeller = ggplot2::as_labeller(category_label)) + private$.ggFacetBreaks()
      }
      if (length(index) == 1L) p <- p + private$.ggItemName(names[index])
      private$.ggPrint(p + ggplot2::coord_cartesian(ylim = c(0, 1)) + ggplot2::labs(x = quote(theta), y = private$.ggLabels$prob) +
                         private$.ggTheme(legend = !is.null(colour_by) || !by_direction) +
                         ggplot2::theme(legend.box = "vertical", legend.key.width = grid::unit(1.6, "cm")))
    },

    .gg_pid = function(model) {
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      index <- private$.plotIndices()
      names <- colnames(model@Data$data)
      mins <- model@Data$mins
      poly <- private$.polytomousType()
      rows <- list()
      for (i in index) {
        it <- mirt::extract.item(model, i)
        icc <- function(t) {
          Th <- matrix(t, ncol = 1)
          if (poly) as.numeric(mirt::expected.item(it, Th, min = mins[i])) else { P <- mirt::probtrace(it, Th); P[, ncol(P)] }
        }
        delta <- stats::optimize(function(t) icc(t), c(-12, 12), maximum = TRUE, tol = 1e-8)$maximum
        top <- max(abs(range - delta))
        distance <- seq(0, top, length.out = 200)
        rows[[length(rows) + 1L]] <- data.frame(item = names[i], theta = distance, y = icc(delta + distance), category = NA, kind = "total",
                                                lo = NA_real_, hi = NA_real_)
      }
      d <- do.call(rbind, rows)
      d$item <- factor(d$item, levels = unique(names[index]))
      several <- length(index) > 1L && !private$.facetItems()
      p <- ggplot2::ggplot()
      p <- if (several) private$.ggScales(private$.ggLines(p, d, colour = "item"), "Item", length(index))
           else private$.ggLines(p, d, fixed = private$.ggColours[["curve"]])
      if (length(index) > 1L && private$.facetItems())
        p <- p + private$.ggFacetWrap(length(index))
      ylab <- if (poly) private$.ggLabels$score else private$.ggLabels$prob
      if (!poly) p <- p + ggplot2::coord_cartesian(ylim = c(0, 1))
      title <- private$.ggItemTitle("Item-person distance response function", "Item-person distance response functions", index)
      if (length(index) == 1L) p <- p + private$.ggItemName(names[index])
      private$.ggDraw(p + ggplot2::labs(x = quote(group("|", theta - delta, "|")), y = ylab) + private$.ggTheme(legend = several))
    },

    .gg_infoloss = function(model) {
      data <- private$.infoLossData(model)
      if (!is.null(data$error)) {
        private$.drawMessage("Error", data$error)
        return(TRUE)
      }
      if (is.matrix(data$loss) && ncol(data$loss) > 1L) {
        groups <- colnames(data$loss)
        d <- data.frame(item = "test", category = NA, kind = "total", theta = rep(as.numeric(data$theta), length(groups)),
                        y = as.numeric(data$loss), lo = NA_real_, hi = NA_real_,
                        group = factor(rep(groups, each = length(data$theta)), levels = groups))
        d$item <- paste("test", d$group)
        p <- private$.ggLines(ggplot2::ggplot(), d, colour = "group") +
          ggplot2::scale_colour_manual(name = "Group", values = private$.ggGroupColours(length(groups), "info")) +
          ggplot2::scale_fill_manual(name = "Group", values = private$.ggGroupColours(length(groups), "info"), guide = "none")
        return(private$.ggPrint(p + ggplot2::labs(x = quote(theta), y = private$.ggLabels$loss) + private$.ggTheme(legend = TRUE)))
      }
      d <- data.frame(item = "test", category = NA, kind = "total", theta = as.numeric(data$theta), y = as.numeric(drop(data$loss)), lo = NA_real_, hi = NA_real_)
      p <- private$.ggLines(ggplot2::ggplot(), d, fixed = private$.ggColours[["info"]])
      private$.ggPrint(p + ggplot2::labs(x = quote(theta), y = private$.ggLabels$loss) + private$.ggTheme())
    },

    .gg_theta = function(model) {
      if (!is.null(private$.knownThetaVar())) {
        private$.drawMessage("Not available", "The latent trait is not estimated when fixed ability estimates are used.")
        return(TRUE)
      }
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      method <- private$.factorScoreMethod()
      colour <- "cornflowerblue"
      if (identical(method, "EAP")) {
        posterior <- tryCatch(mirt::extract.mirt(model, "thetaPosterior")[[1]], error = function(e) NULL)
        if (is.null(posterior) || !all(c("Theta", "posterior") %in% names(posterior))) {
          private$.drawMessage("Not available", "There is no posterior distribution of the latent trait for these estimates.")
          return(TRUE)
        }
        x <- as.numeric(posterior$Theta); w <- as.numeric(posterior$posterior)
        step <- if (length(x) > 1) stats::median(diff(x)) else 1
        d <- data.frame(theta = x, density = w / sum(w) / step)
        layer <- ggplot2::geom_density(data = d, ggplot2::aes(x = theta, y = density), stat = "identity", fill = colour, colour = colour, alpha = 0.25)
      } else {
        theta <- if (!(private$.unipolar() && identical(method, "WML")))
          tryCatch(as.numeric(do.call(mirt::fscores, list(model, method = if (identical(method, "WML")) "WLE" else method))), error = function(e) NULL)
        theta <- theta[is.finite(theta)]
        if (length(theta) < 2) {
          private$.drawMessage("Not available", sprintf("There are not enough finite estimates of the latent trait by the %s method.", method))
          return(TRUE)
        }
        layer <- ggplot2::geom_density(data = data.frame(theta = theta), ggplot2::aes(x = theta), fill = colour, colour = colour, alpha = 0.25)
      }
      p <- ggplot2::ggplot() + layer + ggplot2::coord_cartesian(xlim = range)
      private$.ggPrint(p + ggplot2::labs(x = quote(theta), y = "Probability density") + private$.ggTheme())
    },

    .occ_plot = function(image_occ, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      private$.gg_occ(plotData)
    },
    .scc_plot = function(image_scc, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      private$.gg_scc(plotData)
    },
    .pid_plot = function(image_pid, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      private$.gg_pid(plotData)
    },

    .plotRange = function(draw = TRUE) {
      if (private$.unipolar())
        return(c(private$.unipolarFloor, private$.unipolarCeiling))
      if (!identical(as.character(self$options$plot_range), "fixed")) {
        auto <- private$.autoRange()
        k <- if (is.function(private$.rangeDim)) private$.rangeDim() else NULL
        if (!is.null(auto) && !is.null(k) && k <= nrow(auto$dims)) return(auto$dims[k, ])
        if (!is.null(auto)) return(auto$range)
      }
      lower <- suppressWarnings(as.numeric(self$options$plot_theta_l))
      upper <- suppressWarnings(as.numeric(self$options$plot_theta_u))
      if (length(lower) == 1 && length(upper) == 1 && is.finite(lower) && is.finite(upper) &&
          lower < upper)
        return(c(lower, upper))
      if (draw)
        private$.drawMessage("Error", paste0("The lower limit of the latent distribution range for plots must be ",
                                             "smaller than the upper limit."))
      NULL
    },

    .autoRangeCache = NULL,
    .autoRange = function() {
      model <- tryCatch(private$.plotModel(), error = function(e) NULL)
      if (is.null(model) || !methods::is(model, "AllModelClass")) return(NULL)
      key <- tryCatch(paste(class(model)[1], format(model@Fit$logLik, digits = 12), paste(dim(model@Data$data), collapse = "x"),
                            paste(round(mirt::extract.mirt(model, "parvec"), 8), collapse = ",")), error = function(e) NULL)
      if (!is.null(key) && !is.null(private$.autoRangeCache) && identical(private$.autoRangeCache$key, key))
        return(private$.autoRangeCache$value)
      value <- tryCatch(private$.computeAutoRange(model), error = function(e) NULL)
      private$.autoRangeCache <- list(key = key, value = value)
      value
    },
    .computeAutoRange = function(model) {
      D <- model@Model$nfact
      parts <- if (inherits(model, "MultipleGroupClass")) lapply(seq_len(length(model@Data$groupNames)), function(g) mirt::extract.group(model, g))
               else list(model)
      J <- ncol(model@Data$data)
      dims <- matrix(NA_real_, D, 2)
      cap <- matrix(c(Inf, -Inf), D, 2, byrow = TRUE)
      lo <- rep(Inf, D); hi <- rep(-Inf, D)
      for (m in parts) {
        gp <- mirt::coef(m, simplify = TRUE)
        mu <- as.numeric(if (!is.null(gp$means)) gp$means else rep(0, D)); mu <- rep_len(mu, D)
        sdv <- sqrt(pmax(as.numeric(if (!is.null(gp$cov)) diag(as.matrix(gp$cov)) else rep(1, D)), 1e-8)); sdv <- rep_len(sdv, D)
        cap[, 1] <- pmin(cap[, 1], mu - 6 * sdv); cap[, 2] <- pmax(cap[, 2], mu + 6 * sdv)
        lo <- pmin(lo, mu - 3 * sdv); hi <- pmax(hi, mu + 3 * sdv)
        est <- tryCatch(as.matrix(mirt::fscores(m, method = "EAP", rotate = "none")), error = function(e) NULL)
        if (!is.null(est) && ncol(est) >= D) for (k in seq_len(D)) {
          v <- est[, k]; v <- v[is.finite(v)]
          if (length(v)) { lo[k] <- min(lo[k], min(v)); hi[k] <- max(hi[k], max(v)) }
        }
        for (k in seq_len(D)) {
          grid <- seq(mu[k] - 6 * sdv[k], mu[k] + 6 * sdv[k], length.out = 481)
          Theta <- matrix(rep(mu, each = length(grid)), length(grid), D); Theta[, k] <- grid
          for (i in seq_len(J)) {
            it <- tryCatch(mirt::extract.item(m, i), error = function(e) NULL)
            if (is.null(it)) next
            P <- tryCatch(mirt::probtrace(it, Theta), error = function(e) NULL)
            if (is.null(P) || nrow(P) != length(grid)) next
            change <- rowSums(abs(diff(P)))
            total <- sum(change)
            if (!is.finite(total) || max(change) / (grid[2] - grid[1]) * sdv[k] < 0.1) next
            cum <- cumsum(change) / total
            mid <- (grid[-1] + grid[-length(grid)]) / 2
            lo[k] <- min(lo[k], mid[which(cum >= 0.01)[1]])
            hi[k] <- max(hi[k], mid[which(cum >= 0.99)[1]])
          }
        }
      }
      for (k in seq_len(D)) {
        a <- max(lo[k], cap[k, 1]); b <- min(hi[k], cap[k, 2])
        if (!is.finite(a) || !is.finite(b) || a >= b) return(NULL)
        dims[k, ] <- c(floor(a * 2) / 2, ceiling(b * 2) / 2)
      }
      list(range = c(min(dims[, 1]), max(dims[, 2])), dims = dims)
    },
    .plotRangeDim = function(k, draw = TRUE) {
      if (!identical(as.character(self$options$plot_range), "fixed") && !private$.unipolar()) {
        auto <- private$.autoRange()
        if (!is.null(auto) && k <= nrow(auto$dims)) return(auto$dims[k, ])
      }
      private$.plotRange(draw = draw)
    },


    .timer = function() {
      seconds <- suppressWarnings(as.numeric(self$options$plot_timer))
      if (length(seconds) != 1 || is.na(seconds) || seconds <= 0) 60 else seconds
    },

    .withTimer = function(draw) {
      seconds <- private$.timer()
      reset <- function() setTimeLimit(cpu = Inf, elapsed = Inf, transient = FALSE)
      on.exit(reset(), add = TRUE)
      setTimeLimit(elapsed = seconds, transient = TRUE)
      outcome <- tryCatch(draw(), error = function(e) e)
      reset()
      if (inherits(outcome, "error")) {
        if (!grepl("time limit", conditionMessage(outcome), fixed = TRUE))
          stop(outcome)
        private$.drawMessage("Plot timer ran out.",
                             "Please increase timer duration in Model options -> Technical Specifications")
        return(TRUE)
      }
      outcome
    },

    .drawMessage = function(title, text) {
      graphics::plot.new()
      graphics::text(0.5, 0.58, title, col = "#C00000", font = 2, cex = 1.3)
      graphics::text(0.5, 0.45, paste(strwrap(text, 34), collapse = "\n"),
                     col = "#C00000", cex = 1, adj = c(0.5, 1))
    },


    .shadeColor = "#66666640",

    .empMonotone = function() {
      !(private$.type() %in% c("nominal", "ideal", "ggum", "gum", "ghcm", "hcm"))
    },

    .empMethod = function() {
      if (identical(as.character(self$options$emp_method), "eap") || !private$.empMonotone()) "eap" else "total"
    },

    .empClip = function() {
      value <- suppressWarnings(as.numeric(self$options$emp_clip))
      if (length(value) != 1 || !is.finite(value) || value < 0 || value >= 1) 0.3 else value
    },

    .empRangeSupported = function() {
      private$.itemsReady()
    },

    .empiricalBounds = function(model) {
      if (!isTRUE(self$options$emp_range) || !private$.empRangeSupported() || is.null(model) ||
          private$.parsCalibrated())
        return(NULL)
      if (!is.null(private$.empCache))
        return(if (identical(private$.empCache, NA)) NULL else private$.empCache)
      result <- tryCatch(private$.computeEmpiricalBounds(model), error = function(e) NULL)
      private$.empCache <- if (is.null(result)) NA else result
      result
    },
    .empCache = NULL,

    .computeEapBounds = function(model) {
      theta <- private$.personEstimates(model)
      theta <- theta[is.finite(theta)]
      if (length(theta) == 0)
        return(NULL)
      range(theta)
    },

    .personEstimates = function(model) {
      data <- as.matrix(model@Data$data)
      answered <- rowSums(!is.na(data)) > 0
      theta <- tryCatch(
        private$.mapPersons(do.call(mirt::fscores, c(list(model, method = "EAP", full.scores = TRUE, rotate = "none",
                                                          leave_missing = TRUE, verbose = FALSE), private$.densityArgs()))),
        error = function(e) NULL)
      if (is.null(theta) || length(theta) != length(answered))
        theta <- tryCatch(
          private$.mapPersons(do.call(mirt::fscores, c(list(model, method = "EAP", full.scores = TRUE, rotate = "none"), private$.densityArgs()))),
          error = function(e) NULL)
      if (is.null(theta) || length(theta) != length(answered))
        return(NULL)
      finite <- theta[is.finite(theta)]
      if (length(finite) == 0)
        return(NULL)
      theta[theta == Inf] <- max(finite) + 0.1
      theta[theta == -Inf] <- min(finite) - 0.1
      theta[!answered] <- NA_real_
      theta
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

    .shade = function(plot) {
      bounds <- private$.empiricalBounds(private$.plotModel())
      if (is.null(bounds) || !inherits(plot, "trellis"))
        return(plot)
      if (is.character(plot$panel)) {
        found <- tryCatch(get(plot$panel[1], mode = "function", envir = asNamespace("lattice")), error = function(e) NULL)
        if (!is.null(found))
          plot$panel <- found
      }
      plot + latticeExtra::layer({
        limits <- lattice::current.panel.limits()
        if (is.finite(lo) && lo > limits$xlim[1])
          lattice::panel.rect(xleft = limits$xlim[1], xright = min(lo, limits$xlim[2]),
                              ybottom = limits$ylim[1], ytop = limits$ylim[2], col = shade, border = NA)
        if (is.finite(hi) && hi < limits$xlim[2])
          lattice::panel.rect(xleft = max(hi, limits$xlim[1]), xright = limits$xlim[2],
                              ybottom = limits$ylim[1], ytop = limits$ylim[2], col = shade, border = NA)
      }, data = list(lo = bounds[1], hi = bounds[2], shade = private$.shadeColor), under = FALSE)
    },

    .shadeBase = function() {
      bounds <- private$.empiricalBounds(private$.plotModel())
      if (is.null(bounds))
        return(invisible())
      usr <- graphics::par("usr")
      if (is.finite(bounds[1]) && bounds[1] > usr[1])
        graphics::rect(usr[1], usr[3], min(bounds[1], usr[2]), usr[4], col = private$.shadeColor, border = NA)
      if (is.finite(bounds[2]) && bounds[2] < usr[2])
        graphics::rect(max(bounds[2], usr[1]), usr[3], usr[2], usr[4], col = private$.shadeColor, border = NA)
      invisible()
    },


    .abTypes = c("Rasch", "2PL", "3PL", "3PLu", "4PL", "5PL", "graded", "gpcmIRT", "grsm", "rsm", "pcm",
                 "2PLNRM", "3PLNRM", "3PLuNRM", "4PLNRM"),
    .abSupported  = function() private$.type() %in% private$.abTypes,
    .locSupported = function() private$.type() %in% c(private$.abTypes, "nominal"),

    .mdMap = function() NULL,
    .mapTheta = function(theta) {
      m <- private$.mdMap()
      if (is.null(m)) matrix(theta, ncol = 1) else theta %o% m$comp
    },
    .mapPersons = function(theta) {
      m <- private$.mdMap()
      if (is.null(m)) return(as.numeric(theta))
      theta <- as.matrix(theta)
      as.numeric(theta[, seq_along(m$comp), drop = FALSE] %*% m$comp)
    },
    .supMD = function(expr) {
      m <- private$.mdMap()
      if (is.null(m)) expr else if (!is.null(m$center)) bquote(.(expr)[.(m$center)]) else bquote(.(expr)^MD)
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

    .needPackages = function(packages) {
      missing <- packages[!vapply(packages, requireNamespace, TRUE, quietly = TRUE)]
      if (length(missing) == 0)
        return(TRUE)
      private$.drawMessage("Not available",
                           sprintf("The plot needs the R package%s %s, which %s not installed.",
                                   if (length(missing) > 1) "s" else "", paste(missing, collapse = " and "),
                                   if (length(missing) > 1) "are" else "is"))
      FALSE
    },

    .shadeLayers = function(axis = "x") {
      bounds <- private$.empiricalBounds(private$.plotModel())
      if (is.null(bounds))
        return(list())
      rect <- function(from, to) {
        if (identical(axis, "x"))
          ggplot2::annotate("rect", xmin = from, xmax = to, ymin = -Inf, ymax = Inf, fill = "#666666", alpha = 0.25)
        else
          ggplot2::annotate("rect", xmin = -Inf, xmax = Inf, ymin = from, ymax = to, fill = "#666666", alpha = 0.25)
      }
      c(if (is.finite(bounds[1])) list(rect(-Inf, bounds[1])),
        if (is.finite(bounds[2])) list(rect(bounds[2], Inf)))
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

    .converged = function(model)
      !is.null(model) && isTRUE(tryCatch(mirt::extract.mirt(model, "converged"), error = function(e) TRUE)),

    .distractorWanted = function() isTRUE(self$options$distractor_info) && private$.nested(),

    .distractorInfo = function(model, theta, h = 1e-4) {
      Theta <- matrix(theta, ncol = 1)
      n_items <- ncol(model@Data$data)
      data <- model@Data$data
      key  <- private$.mirtKey()$key
      out <- matrix(NA_real_, length(theta), n_items, dimnames = list(NULL, colnames(data)))
      for (i in seq_len(n_items)) {
        item <- mirt::extract.item(model, i)
        correct <- tryCatch(item@correctcat, error = function(e) NULL)
        if (is.null(correct) || length(correct) != 1 || !is.finite(correct)) {
          cats <- sort(unique(data[!is.na(data[, i]), i]))
          correct <- match(key[i], cats)
        }
        total <- as.numeric(mirt::iteminfo(item, Theta))
        p  <- mirt::probtrace(item, Theta)[, correct]
        dp <- (mirt::probtrace(item, Theta + h)[, correct] - mirt::probtrace(item, Theta - h)[, correct]) / (2 * h)
        out[, i] <- total - dp^2 / (p * (1 - p))
      }
      out
    },

    .gg_distractor = function(model, range) {
      theta <- private$.thetaGrid(range, 300)
      gain <- tryCatch(private$.distractorInfo(model, theta), error = function(e) NULL)
      total <- tryCatch(as.numeric(mirt::testinfo(model, matrix(theta, ncol = 1))), error = function(e) NULL)
      if (is.null(gain) || is.null(total) || any(!is.finite(gain)) || any(!is.finite(total))) {
        private$.drawMessage("Not available", "The information of the distractors could not be computed.")
        return(TRUE)
      }
      labels <- c("Correct response only", "With distractors")
      d <- data.frame(theta = rep(theta, 2), y = c(total - rowSums(gain), total), series = factor(rep(labels, each = length(theta)), levels = labels))
      p <- ggplot2::ggplot(d, ggplot2::aes(x = theta, y = y, colour = series)) + ggplot2::geom_line() +
        ggplot2::scale_colour_manual(name = "Information", values = stats::setNames(c("violetred4", private$.ggColours[["info"]]), labels))
      private$.ggPrint(p + ggplot2::labs(x = quote(theta), y = private$.ggLabels$test_info) + private$.ggTheme(legend = TRUE))
    },

    .fillDistractor = function(fitted_model) {
      if (!private$.distractorWanted())
        return()
      holder <- private$.res()$distractorState
      if (!is.null(holder$state))
        return()
      holder$setState(list(status = "ok"))
    },

    .guessTypes = c(`3PL` = "2PL", `4PL` = "3PLu", `3PLNRM` = "2PLNRM", `4PLNRM` = "3PLuNRM"),

    .examinee = function() {
      st <- tryCatch(private$.res()$examineeState$state, error = function(e) NULL)
      if (is.list(st) && !is.null(st$row)) return(st$row)
      id <- as.character(self$options$examinee_id)
      if (length(id) == 1L && nzchar(id)) return(0)
      person <- suppressWarnings(as.numeric(trimws(as.character(self$options$examinee_value))))
      if (length(person) != 1 || is.na(person) || person < 1 || person != round(person)) 0 else person
    },

    .examineeProblem = function() {
      st <- tryCatch(private$.res()$examineeState$state, error = function(e) NULL)
      if (is.list(st) && !is.null(st$error)) st$error else NULL
    },

    .examineeResolve = function() {
      holder <- private$.res()$examineeState
      holder$setState(NULL)
      id <- as.character(self$options$examinee_id)
      value <- trimws(as.character(self$options$examinee_value))
      if (length(id) != 1L || !nzchar(id) || length(value) != 1L || !nzchar(value) || is.null(self$data[[id]])) return(invisible())
      at <- which(trimws(as.character(self$data[[id]])) == value)
      holder$setState(if (length(at) == 1L) list(row = at) else if (length(at) > 1L)
        list(row = -1, error = sprintf("The value %s of %s is in more than one row.", value, id))
      else list(row = -1, error = sprintf("There is no examinee with the value %s in %s.", value, id)))
      invisible()
    },

    .guessPerson = function() private$.examinee(),

    .prfWanted = function() isTRUE(self$options$prf_on) && private$.examinee() != 0,

    .guessMode = function() if (identical(as.character(self$options$guess_mode), "save")) "save" else "plot",

    .guessAvailable = function() {
      !private$.parsCalibrated() && private$.type() %in% names(private$.guessTypes)
    },

    .guessWanted = function() {
      private$.guessAvailable() && isTRUE(self$options$guess_adv) && private$.guessPerson() != 0
    },

    .guessSaveWanted = function() {
      private$.guessAvailable() && isTRUE(self$options$guess_scores)
    },

    .guessNeeded = function() private$.guessWanted() || private$.guessSaveWanted(),

    .personTheta = function(model) {
      theta <- as.numeric(do.call(mirt::fscores, c(list(model, method = "EAP"), private$.densityArgs())))
      theta[!is.finite(theta)] <- NA_real_
      theta
    },

    .expectedAt = function(model, theta) {
      n_items <- ncol(model@Data$data)
      expected <- matrix(NA_real_, length(theta), n_items)
      known <- !is.na(theta)
      if (any(known))
        expected[known, ] <- if (private$.nested())
          private$.correctProb(model, seq_len(n_items), theta[known])
        else
          mirt::expected.test(model, matrix(theta[known], ncol = 1), individual = TRUE)
      expected
    },

    .guessReduced = function(model) {
      type <- private$.guessTypes[[private$.type()]]
      values <- private$.fitModel(type, pars = "values", null = FALSE)
      if (!is.data.frame(values))
        return(NULL)
      full <- mirt::mod2values(model)
      from <- match(paste(values$item, values$name), paste(full$item, full$name))
      take <- !is.na(from) & values$name != "g"
      values$value[take] <- full$value[from[take]]
      values$est <- FALSE
      private$.fitModel(type, pars = values, null = FALSE)
    },

    .guessAdvantage = function(model, reduced) {
      theta <- private$.personTheta(model)
      advantage <- private$.expectedAt(model, theta) - private$.expectedAt(reduced, theta)
      colnames(advantage) <- colnames(model@Data$data)
      advantage
    },

    .fillGuess = function(fitted_model) {
      if (!private$.guessNeeded())
        return()
      holder <- private$.res()$guessState
      if (!is.null(holder$state))
        return()
      value <- list(status = "failed",
                    problem = "The model without the lower asymptote could not be made.")
      if (!is.null(private$.knownThetaVar())) {
        value$problem <- "The advantage due to guessing is not available when fixed ability estimates are used."
      } else {
        private$.lastFitError <- NULL
        reduced <- tryCatch(private$.guessReduced(fitted_model), error = function(e) {
          private$.lastFitError <- conditionMessage(e)
          NULL
        })
        if (is.null(reduced))
          value$problem <- paste0(value$problem, private$.fitErrorText())
        else {
          advantage <- tryCatch(private$.guessAdvantage(fitted_model, reduced), error = function(e) NULL)
          if (!is.null(advantage))
            value <- list(status = "ok", advantage = advantage)
          else
            value$problem <- "The advantage due to guessing could not be computed for the selected model and data."
        }
      }
      holder$setState(value)
    },

    .ccc_plot = function(image_ccc, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (private$.ggCurves()) return(private$.gg_ccc(plotData))

      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      index <- private$.plotIndices()
      ccc_plot <- if (length(index) == 1)
        private$.itemPlot1(plotData, index, "trace", range)
      else
        private$.itemPlot(plotData, "trace", index, range)

      print(private$.shade(ccc_plot))
      TRUE
    },
    .icc_plot = function(image_icc, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (private$.ggCurves()) return(private$.gg_icc(plotData))

      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      index <- private$.plotIndices()
      icc_plot <- if (private$.nested()) {
        private$.correctPlot(plotData, index, range)
      } else if (length(index) == 1) {
        private$.itemPlot1(plotData, index,
                           if (private$.polytomousType()) "score" else "trace", range)
      } else if (private$.polytomousType()) {
        private$.scorePlot(plotData, index, range)
      } else {
        private$.itemPlot(plotData, "trace", index, range)
      }

      print(private$.shade(icc_plot))
      TRUE
    },
    .iic_plot = function(image_iic, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (private$.ggCurves()) return(private$.gg_iic(plotData))

      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      index <- private$.plotIndices()
      if (length(index) > 1 && private$.categoryInfo()) {
        private$.drawCategoryInfo(plotData, index, range)
        return(TRUE)
      }

      iic_plot <- if (length(index) == 1)
        private$.itemPlot1(plotData, index,
                           if (private$.categoryInfo()) "infocat" else "info", range)
      else if (private$.unipolar())
        private$.infoPlot(plotData, index, range)
      else
        private$.itemPlot(plotData, "infotrace", index, range)

      print(private$.shade(iic_plot))
      TRUE
    },
    .tcc_plot = function(image_tcc, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (private$.ggCurves()) return(private$.gg_tcc(plotData))

      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      if (private$.nested()) {
        print(private$.shade(private$.correctTCC(plotData, range)))
        return(TRUE)
      }
      tcc_plot <- private$.groupTCC(range)
      if (is.null(tcc_plot))
        tcc_plot <- plot(plotData, type = "score", theta_lim = range)
      print(private$.shade(private$.groupTheme(tcc_plot)))
      TRUE
    },
    .tic_plotSingle = function(image_tic, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (private$.ggCurves()) return(private$.gg_tic(plotData))

      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      tic_plot <- plot(plotData,
                       type = if(self$options$tic & self$options$tic_se) {
                         "infoSE"
                       } else {"info"},
                       theta_lim = range)
      print(private$.shade(private$.groupTheme(tic_plot)))
      TRUE
    },
    .rxx_plotSingle = function(image_rxx, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (private$.ggCurves()) return(private$.gg_rxx(plotData))

      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      rxx_plot <- plot(plotData,
                       type = "rxx", theta_lim = range)
      print(private$.shade(rxx_plot))
      TRUE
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
      if (private$.ggCurves()) return(private$.gg_infoloss(plotData))

      data <- private$.infoLossData(plotData)
      if (!is.null(data$error)) {
        private$.drawMessage("Error", data$error)
        return(TRUE)
      }

      graphics::plot(data$theta, data$loss, type = "l",
                     xlab = expression(theta), ylab = "Information loss")
      private$.shadeBase()
      TRUE
    },
    .theta_plotSingle = function(image_theta, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (private$.ggCurves()) return(private$.gg_theta(plotData))

      if (!is.null(private$.knownThetaVar())) {
        private$.drawMessage("Not available",
          "The latent trait is not estimated when fixed ability estimates are used.")
        return(TRUE)
      }
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      method <- private$.factorScoreMethod()

      if (identical(method, "EAP")) {
        posterior <- tryCatch(mirt::extract.mirt(plotData, "thetaPosterior")[[1]], error = function(e) NULL)
        if (is.null(posterior)) {
          private$.drawMessage("Not available",
            "There is no posterior distribution of the latent trait for these estimates.")
          return(TRUE)
        }
        print(stats::update(plot(plotData, type = "posteriorTheta", theta_lim = range), xlim = range))
        return(TRUE)
      }

      theta <- if (!(private$.unipolar() && identical(method, "WML")))
        tryCatch(as.numeric(do.call(mirt::fscores,
                  list(plotData, method = if (identical(method, "WML")) "WLE" else method))),
                 error = function(e) NULL)
      theta <- theta[is.finite(theta)]
      if (length(theta) < 2) {
        private$.drawMessage("Not available",
          sprintf("There are not enough finite estimates of the latent trait by the %s method.", method))
        return(TRUE)
      }
      density <- stats::density(theta, from = range[1], to = range[2], n = 201)
      print(lattice::xyplot(y ~ x, data.frame(x = density$x, y = density$y), type = "l",
                            xlab = expression(theta), ylab = "Density", xlim = range,
                            main = sprintf("Distribution of the %s Estimates of the Latent Trait", method)))
      TRUE
    },
    .itemfit_args = function(model, i, collapse) {
      args <- c(list(model, empirical.plot = i, group.bins = private$.bins()), private$.densityArgs())
      if (collapse && as.numeric(model@Data$K[i]) > 2)
        args$empirical.poly.collapse <- TRUE
      args
    },

    .empiricalPanelSingle = function(model, i, collapse, range) {
      panel <- do.call("itemfit", private$.itemfit_args(model, i, collapse))
      if (inherits(panel, "trellis")) private$.shade(stats::update(panel, xlim = range)) else panel
    },

    .itemfit_plotSingle = function(image_itemfit, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (private$.ggCurves()) return(private$.gg_itemfit(plotData))

      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      index <- if (private$.fitItemsChosen()) private$.fitIndices() else 1L
      if (length(index) == 1) {
        print(private$.empiricalPanel(plotData, index, TRUE, range))
        return(TRUE)
      }

      for (k in seq_along(index)) {
        panel <- private$.empiricalPanel(plotData, index[k], TRUE, range)
        print(panel, split = c(1, k, 1, length(index)), more = k < length(index))
      }
      TRUE
    },
    .bins = function() {
      value <- suppressWarnings(as.integer(self$options$fit_bins))
      if (length(value) != 1 || is.na(value)) 10L else max(2L, min(100L, value))
    },

    .observedTotals = function(model, groups = private$.bins()) {
      data <- as.matrix(model@Data$data)
      storage.mode(data) <- "numeric"
      n_items <- ncol(data)
      if (private$.nested()) {
        key <- private$.mirtKey()$key
        if (is.null(key))
          return(NULL)
        scores <- (data == matrix(key, nrow(data), n_items, byrow = TRUE)) * 1
        highest <- rep(1, n_items)
        floor_total <- 0
      } else {
        scores <- sweep(data, 2, apply(data, 2, min, na.rm = TRUE))
        highest <- pmax(as.numeric(mirt::extract.mirt(model, "K")) - 1, 1)
        floor_total <- sum(model@Data$mins)
      }
      answered <- !is.na(scores)
      share <- rowSums(scores, na.rm = TRUE) / pmax(as.vector(answered %*% highest), 1)
      total <- floor_total + share * sum(highest)

      theta <- private$.personEstimates(model)
      if (is.null(theta) || length(theta) != length(total))
        return(NULL)
      usable <- !is.na(theta) & rowSums(answered) > 0
      n <- sum(usable)
      if (n < 2 * groups)
        return(NULL)
      theta <- theta[usable]
      total <- total[usable]
      order_theta <- order(theta)
      theta <- theta[order_theta]
      total <- total[order_theta]
      cell <- rep(seq_len(groups), each = n %/% groups)
      rest <- n %% groups
      if (rest > 0)
        cell <- c(rep(1L, rest %/% 2), cell, rep(groups, rest - rest %/% 2))
      points <- data.frame(theta = as.numeric(tapply(theta, cell, mean)),
                           score = as.numeric(tapply(total, cell, mean)),
                           n = as.numeric(table(cell)))
      same <- factor(round(points$theta, 8))
      result <- data.frame(theta = as.numeric(tapply(points$theta * points$n, same, sum) / tapply(points$n, same, sum)),
                           score = as.numeric(tapply(points$score * points$n, same, sum) / tapply(points$n, same, sum)))
      result <- result[order(result$theta), , drop = FALSE]
      if (nrow(result) < 2)
        return(NULL)
      data.frame(result, floor = floor_total, top = floor_total + sum(highest), row.names = NULL)
    },

    .test_fit_curve_plotSingle = function(image_tfc, ...) {
      model <- private$.plotModel()
      if (is.null(model)) return(FALSE)
      if (private$.ggCurves()) return(private$.gg_testfitcurve(model))
      if (!is.null(private$.knownThetaVar())) {
        private$.drawMessage("Not available", "The latent trait is not estimated when fixed ability estimates are used.")
        return(TRUE)
      }
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)

      n_items <- ncol(model@Data$data)
      theta <- private$.thetaGrid(range, 200)
      expected <- tryCatch(
        if (private$.nested()) rowSums(private$.correctProb(model, seq_len(n_items), theta))
        else as.numeric(mirt::expected.test(model, matrix(theta, ncol = 1))),
        error = function(e) NULL)
      observed <- tryCatch(private$.observedTotals(model), error = function(e) NULL)
      if (is.null(expected) || is.null(observed)) {
        private$.drawMessage("Not available",
                             if (is.null(expected)) "The expected total score could not be computed for the selected model and data."
                             else sprintf(paste0("The observed total scores could not be computed: there are too few persons with an ",
                                                 "estimate of the latent trait for %d bins (each needs at least two persons)."), private$.bins()))
        return(TRUE)
      }
      labels <- c("Expected", "Observed")
      curves <- data.frame(x = c(theta, observed$theta), y = c(expected, observed$score),
                           series = factor(rep(labels, c(length(theta), nrow(observed))), levels = labels))
      span <- observed$top[1] - observed$floor[1]
      plot <- lattice::xyplot(y ~ x, curves, groups = curves$series,
                     ylim = c(observed$floor[1] - 0.05 * span, observed$top[1] + 0.05 * span),
                     xlab = expression(theta), ylab = expression(T(theta)),
                     main = "Expected and Observed Total Score",
                     panel = function(x, y, groups, subscripts, ...) {
                       series <- groups[subscripts]
                       first <- series == levels(groups)[1]
                       lattice::panel.lines(x[first], y[first], col = "#0080FF", lwd = 2)
                       lattice::panel.points(x[!first], y[!first], col = "black", pch = 16, cex = 1.2)
                     },
                     key = list(space = "bottom", columns = 2, text = list(labels),
                                lines = list(col = c("#0080FF", "black"), lwd = 2, lty = c(1, 0)),
                                points = list(col = c("#0080FF", "black"), pch = c(NA, 16))))
      print(private$.shade(plot))
      TRUE
    },

    .catFitSupported = function() {
      private$.type() %in% c("graded", "gpcmIRT", "grsm", "rsm", "pcm", "nominal", "ggum", "gum", "ghcm", "hcm", "ULL")
    },

    .catfit_plotSingle = function(image_catfit, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (private$.ggCurves()) return(private$.gg_catfit(plotData))
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)

      index <- if (private$.fitItemsChosen()) private$.fitIndices() else 1L
      problem <- NULL
      panels <- lapply(index, function(i) tryCatch(
        private$.empiricalPanel(plotData, i, FALSE, range),
        error = function(e) { problem <<- conditionMessage(e); NULL }))
      drawn <- vapply(panels, inherits, TRUE, what = "trellis")
      if (!any(drawn)) {
        private$.drawMessage("Not available",
                             paste0("The category fit plot could not be drawn for the selected model and items.",
                                    if (!is.null(problem)) paste0(" mirt said: ", trimws(gsub("[[:space:]]+", " ", problem))) else ""))
        return(TRUE)
      }
      if (length(index) == 1) {
        print(panels[[1]])
        return(TRUE)
      }
      for (k in seq_along(index))
        if (drawn[k])
          print(panels[[k]], split = c(1, k, 1, length(index)), more = k < length(index))
      TRUE
    },

    .testfit_plot = function(image_testfit, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (private$.ggCurves()) return(private$.gg_testfit(plotData))

      testfit_plot <- do.call(plot, c(list(plotData, type = "EAPsum", na.rm = TRUE),
                                      private$.densityArgs()))
      print(testfit_plot)
      TRUE
    },
    .prfCurves = function(x, diffs, level = NULL, h = 0.09, points = 101) {
      focal <- seq(0, 1, length.out = points)
      basis <- splines::bs(focal, knots = seq(0, 1, length.out = 11)[2:10], degree = 3,
                           Boundary.knots = c(0, 1), intercept = TRUE)
      kernel <- function(x, diffs) {
        seen <- !is.na(x)
        w <- stats::dnorm(outer(focal, diffs[seen], "-") / h)
        as.numeric((w / rowSums(w)) %*% x[seen])
      }
      project <- function(y) as.numeric(basis %*% solve(crossprod(basis), crossprod(basis, y)))
      est <- kernel(x, diffs)
      out <- list(x = focal, prf = project(est))
      if (!is.null(level)) {
        items <- length(x)
        jack <- vapply(seq_len(items), function(it) kernel(x[-it], diffs[-it]), numeric(points))
        se <- sqrt(((items - 1) / items) * rowSums((jack - rowMeans(jack))^2))
        crit <- stats::qnorm(level)
        out$low <- project(est - crit * se)
        out$high <- project(est + crit * se)
      }
      out
    },

    .prfFlatNote = function(x, mins = 0) {
      seen <- !is.na(x)
      if (!any(seen))
        return(invisible())
      correct <- x[seen] > rep_len(mins, length(x))[seen]
      if (length(unique(correct)) > 1)
        return(invisible())
      usr <- graphics::par("usr")
      graphics::text(mean(usr[1:2]), mean(usr[3:4]),
                     paste(strwrap(sprintf("All responses of this person are %s, so the function is flat at %d.",
                                           if (correct[1]) "correct" else "incorrect", as.integer(correct[1])), 30), collapse = "\n"),
                     col = "#C00000", font = 2, cex = 1)
    },

    .prfCalibrated = function(model) {
      bad <- private$.examineeProblem()
      if (!is.null(bad)) { private$.drawMessage("Error", bad); return(TRUE) }
      id <- suppressWarnings(as.integer(private$.examinee()))
      n  <- nrow(model@Data$data) + length(model@Data$completely_missing)
      keep <- setdiff(seq_len(n), model@Data$completely_missing)
      if (length(id) != 1 || is.na(id) || id < 1 || id > n || !(id %in% keep)) {
        private$.drawMessage("Not available", if (length(id) == 1 && !is.na(id) && id >= 1 && id <= n)
          "This person has no responses." else sprintf("There is no person with the number %s.", format(private$.examinee())))
        return(TRUE)
      }
      x <- as.numeric(model@Data$data[match(id, keep), ])
      theta <- seq(-6, 6, length.out = 241)
      w <- stats::dnorm(theta)
      w <- w / sum(w)
      expected <- vapply(seq_len(ncol(model@Data$data)), function(i)
        sum(w * as.numeric(mirt::expected.item(mirt::extract.item(model, i), matrix(theta, ncol = 1), 0))), 0)
      level <- NULL
      if (isTRUE(self$options$prf_bands)) {
        level <- private$.ciLevel()
        if (is.null(level)) level <- 95
        level <- level / 100
      }
      curve <- private$.prfCurves(x, 1 - expected, level)

      op <- graphics::par(mar = c(4, 4, 2, 1) + 0.1, las = 1)
      on.exit(graphics::par(op), add = TRUE)
      graphics::plot(1, type = "n", axes = FALSE, ann = FALSE, frame.plot = TRUE, xlim = c(0, 1), ylim = c(0, 1))
      graphics::axis(1, at = seq(0, 1, by = 0.2))
      graphics::mtext(side = 1, text = "b", line = 2.5, col = "black", cex = 1.5, font = 1)
      graphics::axis(2, at = seq(0, 1, by = 0.2))
      graphics::mtext(side = 2, text = "P(b)", line = 2.8, col = "black", cex = 1.5, font = 1, las = 3)
      if (!is.null(curve$low)) {
        graphics::polygon(c(curve$x, rev(curve$x)), c(curve$high, rev(curve$low)), col = "lightpink1", border = NA)
        graphics::lines(curve$x, curve$low, lty = 2, lwd = 1.5)
        graphics::lines(curve$x, curve$high, lty = 2, lwd = 1.5)
      }
      graphics::lines(curve$x, curve$prf, lwd = 2)
      graphics::mtext(side = 3, text = paste0("PRF (respID # ", id, ")"), line = 0.5, col = "black", cex = 1.5, font = 2)
      private$.prfFlatNote(x)
      TRUE
    },

    .prf_plot = function(image_prf, ...) {
      model <- private$.plotModel()
      if (is.null(model)) return(FALSE)
      bad <- private$.examineeProblem()
      if (!is.null(bad)) { private$.drawMessage("Error", bad); return(TRUE) }
      id <- suppressWarnings(as.integer(private$.examinee()))
      n  <- nrow(model@Data$data) + length(model@Data$completely_missing)
      keep <- setdiff(seq_len(n), model@Data$completely_missing)
      if (length(id) != 1 || is.na(id) || id < 1 || id > n || !(id %in% keep)) {
        private$.drawMessage("Not available", if (length(id) == 1 && !is.na(id) && id >= 1 && id <= n)
          "This person has no responses." else sprintf("The examinee number must be a whole number from 1 to %d.", n))
        return(TRUE)
      }
      calibrated <- private$.parsCalibrated()
      X <- as.matrix(model@Data$data)
      storage.mode(X) <- "numeric"
      if (!calibrated) X <- sweep(X, 2, model@Data$mins)
      x <- as.numeric(X[match(id, keep), ])
      diffs <- if (calibrated) {
        theta <- seq(-6, 6, length.out = 241)
        w <- stats::dnorm(theta); w <- w / sum(w)
        1 - vapply(seq_len(ncol(X)), function(i)
          sum(w * as.numeric(mirt::expected.item(mirt::extract.item(model, i), matrix(theta, ncol = 1), 0))), 0)
      } else 1 - colMeans(X, na.rm = TRUE)
      level <- NULL
      if (isTRUE(self$options$prf_bands)) {
        level <- private$.ciLevel()
        if (is.null(level)) level <- 95
        level <- level / 100
      }
      curve <- private$.prfCurves(x, diffs, level)
      colour <- "aquamarine4"
      p <- ggplot2::ggplot()
      if (!is.null(curve$low))
        p <- p + ggplot2::geom_ribbon(data = data.frame(b = curve$x, lo = curve$low, hi = curve$high),
                                      ggplot2::aes(x = b, ymin = lo, ymax = hi), fill = colour, alpha = 0.25)
      p <- p + ggplot2::geom_line(data = data.frame(b = curve$x, y = curve$prf), ggplot2::aes(x = b, y = y), colour = colour,
                                  linewidth = 1) +
        ggplot2::scale_x_continuous(breaks = seq(0, 1, by = 0.2)) +
        ggplot2::scale_y_continuous(breaks = seq(0, 1, by = 0.2)) +
        ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
        ggplot2::labs(x = quote(italic(b)), y = "jamirtPb", caption = private$.ggExamineeText()) +
        private$.ggTheme()
      seen <- !is.na(x)
      if (any(seen) && length(unique(x[seen] > 0)) == 1)
        p <- p + ggplot2::annotate("text", x = 0.5, y = 0.5, colour = "#C00000", fontface = "bold", size = 14 / ggplot2::.pt,
                                   label = paste(strwrap(sprintf("All responses of this person are %s, so the function is flat at %d.",
                                                                 if (x[seen][1] > 0) "correct" else "incorrect", as.integer(x[seen][1] > 0)),
                                                         30), collapse = "\n"))
      private$.ggDraw(p)
    },

    .ggExamineeText = function() {
      id <- as.character(self$options$examinee_id)
      value <- trimws(as.character(self$options$examinee_value))
      paste0("Examinee: ", if (length(id) == 1L && nzchar(id) && length(value) == 1L && nzchar(value)) value else format(private$.examinee()))
    },

    .pfitPrepare = function(fitted_model) {
      image <- private$.res()$pfit_plot
      if (is.null(image)) return(invisible())
      stat <- private$.pfStat("fit")
      wanted <- isTRUE(private$.ggOption("pf_plot")) && !is.null(stat)
      image$setVisible(wanted)
      if (!wanted) return(invisible())
      problem <- private$.pfUnavailableNote(stat)
      if (!is.null(problem)) { image$setState(list(problem = problem)); return(invisible()) }
      object <- private$.pfObject(fitted_model, stat)
      rows <- setdiff(seq_len(nrow(fitted_model@Data$data) + length(fitted_model@Data$completely_missing)),
                      fitted_model@Data$completely_missing)
      theta <- tryCatch(as.numeric(do.call(mirt::fscores, c(list(fitted_model, method = "EAP"), private$.densityArgs()))[, 1]),
                        error = function(e) NULL)
      if (!is.null(object) && !is.null(theta) && length(theta) == length(object$scores) && length(theta) != length(rows))
        rows <- seq_along(theta)
      if (is.null(object) || is.null(theta) || length(theta) != length(rows)) {
        image$setState(list(problem = sprintf("The person-fit statistic %s could not be computed for the selected model and data.",
                                              private$.pfNames[[stat]])))
        return(invisible())
      }
      full <- rep(NA_real_, length(object$scores)); full[rows] <- theta
      group <- if (private$.ggMulti(fitted_model)) as.character(private$.personGroups(fitted_model)) else NULL
      ok <- is.finite(full) & is.finite(object$scores)
      image$setState(list(stat = stat, theta = full[ok], y = object$scores[ok], group = if (!is.null(group)) group[ok],
                          groups = if (!is.null(group)) as.character(fitted_model@Data$groupNames)))
      invisible()
    },

    .pfit_plot = function(image, ...) {
      st <- image$state
      if (!is.list(st)) return(FALSE)
      if (!is.null(st$problem)) { private$.drawMessage("Not available", st$problem); return(TRUE) }
      if (!length(st$theta)) {
        private$.drawMessage("Not available", "No examinee has both a person-fit statistic and an estimate of the latent trait.")
        return(TRUE)
      }
      d <- data.frame(theta = st$theta, y = st$y)
      p <- if (is.null(st$group)) ggplot2::ggplot(d, ggplot2::aes(x = theta, y = y)) +
             ggplot2::geom_point(colour = "khaki3", size = 2, alpha = 0.8)
           else {
             d$group <- factor(st$group, levels = st$groups)
             ggplot2::ggplot(d, ggplot2::aes(x = theta, y = y, colour = group)) + ggplot2::geom_point(size = 2, alpha = 0.8) +
               ggplot2::scale_colour_manual(name = "Group", values = private$.ggGroupColours(length(st$groups), "curve"))
           }
      p <- p + ggplot2::labs(x = quote(theta), y = private$.pfNames[[st$stat]]) + private$.ggTheme(legend = !is.null(st$group))
      private$.ggDraw(p)
    },


    .ab_plotSingle = function(image_ab, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (!private$.needPackages(c("ggplot2", "ggrepel"))) return(TRUE)

      loc <- private$.itemLocations(plotData)
      loc <- if (!is.null(loc)) loc[is.finite(loc$a) & is.finite(loc$b), , drop = FALSE]
      if (is.null(loc) || nrow(loc) == 0) {
        private$.drawMessage("Not available", "The discriminations and the difficulties of the items could not be computed.")
        return(TRUE)
      }
      plot <- ggplot2::ggplot(loc, ggplot2::aes(x = b, y = a, label = item)) +
        private$.shadeLayers("x") +
        ggplot2::geom_point() +
        ggrepel::geom_text_repel(max.overlaps = Inf, size = 12 / ggplot2::.pt, colour = "black", box.padding = 0.15, point.padding = 0.1,
                                 min.segment.length = 0.4, segment.colour = "grey60", segment.size = 0.3, seed = 1) +
        private$.ggTheme() +
        ggplot2::labs(x = private$.supMD(quote(italic(b))), y = private$.supMD(quote(italic(a))))
      print(plot)
      TRUE
    },

    .wright_plotSingle = function(image_wright, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (!private$.needPackages(c("ggplot2", "patchwork"))) return(TRUE)
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)
      if (!is.null(private$.knownThetaVar())) {
        private$.drawMessage("Not available", "The latent trait is not estimated when fixed ability estimates are used.")
        return(TRUE)
      }

      loc <- private$.itemLocations(plotData)
      theta <- tryCatch(private$.mapPersons(do.call(mirt::fscores, c(list(plotData, rotate = "none"), private$.densityArgs()))),
                        error = function(e) NULL)
      theta <- theta[is.finite(theta)]
      if (is.null(loc) || length(theta) < 2 || stats::var(theta) <= 0) {
        private$.drawMessage("Not available", "The item-person map could not be drawn for the selected model and data.")
        return(TRUE)
      }
      loc <- loc[is.finite(loc$b), , drop = FALSE]
      if (nrow(loc) == 0) {
        private$.drawMessage("Not available", "No item has a location on this dimension.")
        return(TRUE)
      }
      loc$item <- factor(loc$item, levels = loc$item)

      persons <- ggplot2::ggplot(data.frame(theta = theta), ggplot2::aes(x = theta)) +
        do.call(ggplot2::geom_density, c(list(fill = "cornflowerblue", colour = "cornflowerblue", alpha = 0.25),
                                         private$.lineWidth(0.825))) +
        ggplot2::scale_x_continuous(limits = range, expand = c(0, 0)) +
        ggplot2::scale_y_reverse() +
        ggplot2::coord_flip() +
        private$.ggTheme() +
        ggplot2::theme(axis.line.y = ggplot2::element_blank(), axis.text.y = ggplot2::element_blank(),
                       axis.ticks.y = ggplot2::element_blank(), axis.title.y = ggplot2::element_blank(),
                       axis.line.x = ggplot2::element_line(arrow = grid::arrow(length = grid::unit(0.4, "cm"), type = "open", ends = "first"))) +
        ggplot2::labs(y = "Probability density")
      items <- ggplot2::ggplot(loc, ggplot2::aes(x = item, y = b)) +
        ggplot2::geom_point() +
        ggplot2::scale_y_continuous(limits = range, expand = c(0, 0), position = "right") +
        private$.ggTheme() +
        ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5, size = 16, colour = "black"),
                       axis.line.x = ggplot2::element_line()) +
        ggplot2::labs(x = "Item", y = if (is.null(private$.mdMap())) quote(theta / italic(b)) else bquote(.(private$.supMD(quote(theta))) / .(private$.supMD(quote(italic(b))))))
      map <- (persons + items + patchwork::plot_layout(widths = c(3, 5))) &
        ggplot2::theme(plot.margin = ggplot2::margin(5.5, 0, 0, 5.5))
      suppressWarnings(print(map))
      TRUE
    },

    .lineWidth = function(width) {
      version <- tryCatch(as.character(utils::packageVersion("ggplot2")), error = function(e) "0")
      if (utils::compareVersion(version, "3.4.0") >= 0) list(linewidth = width) else list(size = width)
    },

    .guttmanPalettes = list(
      ylgnbu        = c("#FFFFD9", "#EDF8B1", "#C7E9B4", "#7FCDBB", "#41B6C4", "#1D91C0", "#225EA8", "#253494", "#081D58"),
      viridis       = c("#FDE725", "#AADC32", "#5DC863", "#27AD81", "#21908C", "#2C728E", "#3B528B", "#472D7B", "#440154"),
      plasma        = c("#F0F921", "#FDC328", "#F89441", "#E56B5D", "#CC4678", "#A92395", "#7E03A8", "#4C02A1", "#0D0887"),
      magma         = c("#FCFDBF", "#FEC287", "#FB8861", "#E65164", "#B63679", "#822681", "#51127C", "#1D1147", "#000004"),
      inferno       = c("#FCFFA4", "#F9CB35", "#F98E09", "#E45A31", "#BC3754", "#8A226A", "#57106E", "#210C4A", "#000004"),
      cividis       = c("#FFEA46", "#E0CB5E", "#BCAF6F", "#9B9477", "#7C7B78", "#61646F", "#414D6B", "#05366E", "#00204D"),
      rocket        = c("#FAEBDD", "#F6BB97", "#F4875E", "#EC4B3E", "#CB1B4F", "#961C5B", "#611F53", "#30173A", "#03051A"),
      mako          = c("#E0F7E1", "#A0DDC2", "#48C2B4", "#00A5B3", "#007FA8", "#375788", "#423460", "#311A35", "#070707"),
      blues         = c("#DEEBF7", "#C9DCF0", "#A8CEE4", "#7FB8DA", "#579FCD", "#3785BF", "#1C68AE", "#084C95", "#07306B"),
      greens        = c("#E5F4DF", "#CAEAC3", "#AADDA4", "#85CB83", "#5BB769", "#369E53", "#1B833E", "#006729", "#00441A"),
      ylorrd        = c("#FFFFCC", "#FFEDA0", "#FED976", "#FEB24C", "#FD8D3C", "#FC4E2A", "#E31A1C", "#BD0026", "#800026"),
      greys         = c("#ECECEC", "#DBDBDB", "#C3C3C3", "#A4A4A4", "#848484", "#666666", "#464646", "#212121", "#000000"),
      turbo         = c("#30123B", "#466BE3", "#28BCEB", "#32F298", "#A4FC3C", "#EECF3A", "#FB7E21", "#D02F05", "#7A0403"),
      rainbow       = c("#8000FF", "#4062FA", "#00B5EB", "#40ECD4", "#80FFB4", "#C0EB8D", "#FFB360", "#FF5F30", "#FF0000"),
      jet           = c("#000080", "#0000FF", "#0080FF", "#16FFE1", "#7DFF7A", "#E4FF13", "#FF9400", "#FF1E00", "#800000"),
      spectral      = c("#5E4FA2", "#3F97B7", "#89D0A4", "#D8EF9B", "#FFFEBE", "#FED27F", "#F88C51", "#DC484C", "#9E0142"),
      rdylgn        = c("#A50026", "#DE402E", "#F98E52", "#FED481", "#FEFFBE", "#CBE982", "#84CA66", "#2AA054", "#006837"),
      coolwarm      = c("#3B4CC0", "#6282EA", "#8DB0FE", "#B9D0F9", "#DDDCDC", "#F5C4AC", "#F4987A", "#DD5F4B", "#B40426"),
      tealyellowred = c("#3B99B1", "#45ADA3", "#7CBA96", "#ADC491", "#EACB2B", "#E9AE1D", "#E78F0A", "#EA6900", "#F5191C"),
      sunset        = c("#F3E79A", "#F8CD86", "#F9B282", "#F6978A", "#ED7C97", "#D868A3", "#BC5AA9", "#9A51A7", "#704D9E")),

    .guttmanPalette = function() {
      chosen <- as.character(self$options$guttman_palette)
      if (length(chosen) != 1 || !(chosen %in% names(private$.guttmanPalettes)))
        chosen <- "ylgnbu"
      private$.guttmanPalettes[[chosen]]
    },

    .dataRange = function(model) {
      bounds <- if (private$.empRangeSupported() && !is.null(model) && !private$.parsCalibrated())
        tryCatch(private$.computeEmpiricalBounds(model, if (private$.empMonotone()) "total" else "eap"),
                 error = function(e) NULL)
      fallback <- private$.plotRange(draw = FALSE)
      if (is.null(fallback))
        fallback <- c(-6, 6)
      if (length(bounds) != 2)
        bounds <- c(NA_real_, NA_real_)
      lower <- if (is.finite(bounds[1])) bounds[1] else fallback[1]
      upper <- if (is.finite(bounds[2])) bounds[2] else fallback[2]
      if (lower < upper) c(lower, upper) else fallback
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
    },

    .modalColours = function(n) {
      anchors <- c("#440154", "#482979", "#3E4C8A", "#306A8E", "#24868E", "#1FA187", "#3DBC74", "#7AD151")
      grDevices::colorRampPalette(anchors)(max(n, 1))
    },

    .modalShelves = function(model, i, theta) {
      probs <- mirt::probtrace(mirt::extract.item(model, i), private$.mapTheta(theta))
      modal <- max.col(probs, ties.method = "first")
      runs <- rle(modal)
      ends <- cumsum(runs$lengths)
      starts <- c(1, utils::head(ends, -1) + 1)
      edges <- (theta[utils::head(ends, -1)] + theta[utils::tail(starts, -1)]) / 2
      shelves <- data.frame(xmin = c(min(theta), edges), xmax = c(edges, max(theta)), index = runs$values)
      shelves[!is.na(shelves$index), , drop = FALSE]
    },

    .modalLocations = function(model, i) {
      item <- mirt::extract.item(model, i)
      cls <- class(item)[1]
      K <- ncol(mirt::probtrace(item, private$.mapTheta(0)))
      two <- c(-1, 1)
      linear <- function(f) {
        if (!all(is.finite(f)) || abs(f[2] - f[1]) < 1e-10) return(NA_real_)
        two[1] - f[1] * (two[2] - two[1]) / (f[2] - f[1])
      }
      out <- NULL
      if (cls == "dich") {
        v <- mirt::mod2values(model); v <- v[v$item == colnames(model@Data$data)[i] & v$group == v$group[1], ]
        slopes <- v$value[grepl("^a[0-9]+$", v$name)]; d <- v$value[v$name == "d"]
        m <- private$.mdMap()
        a <- if (is.null(m)) slopes[1] else sum(slopes * m$comp[seq_along(slopes)])
        if (length(a) == 1 && length(d) == 1 && abs(a) > 1e-10) out <- data.frame(x = -d / a, index = 2L, left = 1L)
      } else if (cls %in% c("graded", "grsmIRT")) {
        P <- mirt::probtrace(item, private$.mapTheta(two))
        out <- data.frame(x = vapply(2:K, function(k) linear(stats::qlogis(rowSums(P[, k:K, drop = FALSE]))), 0), index = 2:K, left = 1:(K - 1))
      } else if (cls %in% c("gpcm", "gpcmIRT", "nominal")) {
        P <- mirt::probtrace(item, private$.mapTheta(two))
        out <- data.frame(x = vapply(2:K, function(k) linear(log(P[, k]) - log(P[, k - 1])), 0), index = 2:K, left = 1:(K - 1))
      } else if (cls %in% c("ideal", "ggum", "Luo2001")) {
        grid <- seq(-10, 10, by = 0.001)
        P <- mirt::probtrace(item, private$.mapTheta(grid))
        out <- data.frame(x = grid[which.max(P[, K])], index = K, left = K)
      } else if (cls == "ull") {
        grid <- exp(seq(log(1e-4), log(1e4), length.out = 20001))
        P <- mirt::probtrace(item, private$.mapTheta(grid))
        out <- data.frame(x = grid[which.min(abs(P[, 2] - 0.5))], index = 2L, left = 1L)
      }
      if (is.null(out)) return(NULL)
      out[is.finite(out$x), , drop = FALSE]
    },

    .modalDiamonds = function(marks, y0, hw, hh) {
      if (is.null(marks) || nrow(marks) == 0) return(NULL)
      out <- lapply(seq_len(nrow(marks)), function(j) {
        m <- marks[j, ]
        left <- data.frame(id = paste0(j, "L"), x = m$x + c(-hw, 0, 0), y = y0 + c(0, hh, -hh), value = m$low)
        right <- data.frame(id = paste0(j, "R"), x = m$x + c(0, hw, 0), y = y0 + c(hh, 0, -hh), value = m$high)
        outline <- data.frame(id = paste0(j, "O"), x = m$x + c(-hw, 0, hw, 0), y = y0 + c(0, hh, 0, -hh), value = NA)
        r <- rbind(cbind(left, part = "fill"), cbind(right, part = "fill"), cbind(outline, part = "outline"))
        if (!is.null(m$group)) r$group <- m$group
        r
      })
      do.call(rbind, out)
    },

    .modal_plotSingle = function(image_modal, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      if (!private$.needPackages("ggplot2")) return(TRUE)
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)

      index <- private$.plotIndices()
      item_names <- colnames(plotData@Data$data)
      K <- as.numeric(mirt::extract.mirt(plotData, "K"))
      lowest <- as.numeric(plotData@Data$mins)
      index <- index[index <= length(item_names)]
      theta <- seq(range[1], range[2], length.out = 1001)
      problem <- NULL
      shelves <- lapply(index, function(i) tryCatch({
        found <- private$.modalShelves(plotData, i, theta)
        if (nrow(found) == 0) NULL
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
      shelves$panel <- factor(shelves$item, levels = labels)

      values <- seq(min(lowest), max(lowest + K - 1))
      colours <- stats::setNames(if (private$.ggCurves() || !is.null(private$.mdMap())) private$.ggPalette(length(values))
                                 else private$.modalColours(length(values)), values)
      shelves$category <- factor(shelves$value, levels = values)
      blank <- data.frame(panel = factor(rep(labels, each = 2), levels = labels),
                          value = as.vector(rbind(lowest[index], lowest[index] + K[index] - 1)))
      marks <- do.call(rbind, lapply(index, function(i) {
        m <- tryCatch(private$.modalLocations(plotData, i), error = function(e) NULL)
        if (is.null(m) || nrow(m) == 0) return(NULL)
        m <- m[m$x >= range[1] & m$x <= range[2], , drop = FALSE]
        if (nrow(m) == 0) NULL else data.frame(panel = item_names[i], x = m$x, low = lowest[i] + m$left - 1, high = lowest[i] + m$index - 1)
      }))

      diamonds <- function(item) {
        mk <- if (is.null(marks)) NULL else marks[marks$panel == item, , drop = FALSE]
        if (is.null(mk) || nrow(mk) == 0) return(NULL)
        i <- index[match(item, labels)]
        poly <- private$.modalDiamonds(mk, y0 = lowest[i] - 0.5, hw = 0.016 * diff(range), hh = 0.045 * K[i])
        poly$category <- factor(poly$value, levels = values)
        list(ggplot2::geom_polygon(data = poly[poly$part == "fill", ], mapping = ggplot2::aes(x = x, y = y, group = id, fill = category),
                                   colour = NA, inherit.aes = FALSE, show.legend = FALSE),
             ggplot2::geom_polygon(data = poly[poly$part == "outline", ], mapping = ggplot2::aes(x = x, y = y, group = id),
                                   fill = NA, colour = "black", linewidth = 0.5, inherit.aes = FALSE, show.legend = FALSE))
      }
      one <- function(item) {
        sh <- shelves[shelves$panel == item, , drop = FALSE]
        bl <- blank[blank$panel == item, , drop = FALSE]
        ggplot2::ggplot(sh) +
          do.call(ggplot2::geom_segment,
                  c(list(mapping = ggplot2::aes(x = xmin, xend = xmax, y = value, yend = value, colour = category),
                         lineend = "butt"), private$.lineWidth(3))) +
          ggplot2::geom_blank(data = bl, mapping = ggplot2::aes(y = value), inherit.aes = FALSE) +
          do.call(ggplot2::geom_segment,
                  c(list(data = data.frame(xmin = NA_real_, xmax = NA_real_, value = NA_real_,
                                           category = factor(values, levels = values)),
                         mapping = ggplot2::aes(x = xmin, xend = xmax, y = value, yend = value, colour = category),
                         na.rm = TRUE), private$.lineWidth(3))) +
          private$.shadeLayers("x") +
          diamonds(item) +
          ggplot2::scale_fill_manual(values = colours, limits = names(colours), drop = FALSE, guide = "none") +
          ggplot2::coord_cartesian(xlim = range, ylim = c(lowest[index[match(item, labels)]] - 0.5, lowest[index[match(item, labels)]] + K[index[match(item, labels)]] - 0.5),
                                   expand = FALSE, clip = "off") +
          ggplot2::scale_colour_manual(name = "Answer category", values = colours, limits = names(colours), drop = FALSE) +
          ggplot2::scale_y_continuous(breaks = function(limits) seq(ceiling(limits[1] - 1e-8), floor(limits[2] + 1e-8)),
                                      expand = c(0, 0.5)) +
          ggplot2::guides(colour = ggplot2::guide_legend(nrow = ceiling(length(values) / 6))) +
          private$.ggItemName(item) +
          ggplot2::labs(x = private$.supMD(quote(theta)), y = "Modal category") +
          private$.ggTheme(legend = TRUE) +
          ggplot2::theme(panel.grid.major.x = ggplot2::element_line(colour = "grey70", linetype = "dashed", linewidth = 0.3),
                         axis.text.x = ggplot2::element_text(margin = ggplot2::margin(t = if (!is.null(marks)) 14 else 2.2)))
      }
      plots <- lapply(labels, one)
      if (length(plots) == 1L)
        return(private$.ggDraw(plots[[1]]))
      last <- length(plots)
      plots[-last] <- lapply(plots[-last], function(p) p + ggplot2::theme(legend.position = "none"))
      private$.ggDraw(patchwork::wrap_plots(plots, ncol = 1, heights = c(rep(1, last - 1L), 1.3)))
    },


    .distractor_plot = function(image_distractor, ...) {
      nested <- private$.plotModel()
      if (is.null(nested)) return(FALSE)
      state <- private$.res()$distractorState$state
      if (is.null(state)) return(FALSE)
      if (!identical(state$status, "ok")) {
        private$.drawMessage("Not available", state$problem)
        return(TRUE)
      }
      range <- private$.plotRange()
      if (is.null(range)) return(TRUE)

      if (private$.ggCurves()) return(private$.gg_distractor(nested, range))
      theta <- seq(range[1], range[2], length.out = 300)
      gain <- tryCatch(private$.distractorInfo(nested, theta), error = function(e) NULL)
      if (is.null(gain) || any(!is.finite(gain))) {
        private$.drawMessage("Not available", "The information of the distractors could not be computed.")
        return(TRUE)
      }
      index <- private$.plotIndices()
      index <- index[index >= 1 & index <= ncol(gain)]
      names_all <- colnames(gain)
      labels <- c("Test (all items)", names_all[index])
      curves <- data.frame(I = c(rowSums(gain), as.numeric(gain[, index, drop = FALSE])),
                           Theta = rep(theta, 1 + length(index)),
                           series = factor(rep(labels, each = length(theta)), levels = labels))
      colours <- c("#000000", grDevices::hcl.colors(max(length(index), 1), "Dark 3")[seq_along(index)])
      plot <- lattice::xyplot(I ~ Theta, curves, groups = curves$series, type = "l",
                     xlab = expression(theta), ylab = "Additional information",
                     main = "Information gained from distractors",
                     par.settings = list(superpose.line = list(col = colours, lwd = c(3, rep(2, length(index))))),
                     panel = function(x, y, ...) {
                       lattice::panel.abline(h = 0, col = "grey60", lty = 2)
                       lattice::panel.superpose(x, y, ..., panel.groups = lattice::panel.xyplot)
                     },
                     auto.key = list(space = "bottom", points = FALSE, lines = TRUE, columns = min(4, length(labels))))
      print(private$.shade(plot))
      TRUE
    },


    .guess_plot = function(image_guess, ...) {
      plotData <- private$.plotModel()
      if (is.null(plotData)) return(FALSE)
      state <- private$.res()$guessState$state
      if (is.null(state)) return(FALSE)
      if (!identical(state$status, "ok")) {
        private$.drawMessage("Not available", state$problem)
        return(TRUE)
      }
      advantage <- state$advantage
      bad <- private$.examineeProblem()
      if (!is.null(bad)) { private$.drawMessage("Error", bad); return(TRUE) }
      person <- private$.guessPerson()
      if (person < 1 || person != round(person) || person > nrow(advantage)) {
        private$.drawMessage("Error", sprintf("The examinee number must be a whole number from 1 to %d.", nrow(advantage)))
        return(TRUE)
      }
      values <- advantage[person, ]
      if (all(is.na(values))) {
        private$.drawMessage("Not available", sprintf("There is no estimate of the latent trait for examinee %d.", person))
        return(TRUE)
      }
      items <- colnames(advantage)
      n_items <- length(items)
      lower <- tryCatch({
        pars <- mirt::mod2values(plotData)
        found <- pars[pars$name == "g", , drop = FALSE]
        stats::setNames(as.numeric(found$value), found$item)[items]
      }, error = function(e) rep(NA_real_, n_items))
      labels <- c("Advantage due to guessing", if (private$.slopeIntercept()) "g" else "c")
      curves <- data.frame(item = factor(rep(items, 2), levels = items), y = c(as.numeric(values), as.numeric(lower)),
                           series = factor(rep(labels, each = n_items), levels = labels))
      finite <- curves$y[is.finite(curves$y)]
      ylim <- c(min(0, finite), 1)
      ticks <- pretty(ylim)
      ticks <- ticks[ticks >= ylim[1] - 1e-9 & ticks <= 1 + 1e-9]
      colours <- stats::setNames(as.character(grDevices::palette.colors(3, "Set 1"))[1:2], labels)
      plot <- ggplot2::ggplot(curves, ggplot2::aes(x = item, y = y, colour = series, linetype = series, group = series)) +
        ggplot2::geom_hline(yintercept = 0, colour = "grey60", linetype = "dashed", linewidth = 0.4) +
        ggplot2::geom_line(linewidth = 0.9, na.rm = TRUE) +
        ggplot2::geom_point(size = 2, na.rm = TRUE) +
        ggplot2::scale_colour_manual(name = NULL, values = colours) +
        ggplot2::scale_linetype_manual(name = NULL, values = stats::setNames(c("solid", "dashed"), labels)) +
        ggplot2::scale_y_continuous(breaks = ticks, labels = format(ticks, nsmall = 1)) +
        ggplot2::coord_cartesian(ylim = ylim) +
        ggplot2::labs(x = "Item", y = "jamirtP", subtitle = private$.ggExamineeText()) +
        private$.ggTheme(legend = TRUE) +
        ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, vjust = 1, size = 16, colour = "black"),
                       plot.subtitle = ggplot2::element_text(size = 14, colour = "black", hjust = 1),
                       plot.subtitle.position = "panel", legend.key.width = grid::unit(1.4, "cm"))
      private$.ggDraw(plot)
      TRUE
    }
  )
)

local({
  methods <- IRTDIFClass$private_methods
  for (name in c("ccc_plot", "icc_plot", "iic_plot", "tcc_plot", "tic_plot", "rxx_plot", "infoloss_plot",
                 "theta_plot", "itemfit_plot", "testfit_plot", "prf_plot", "pfit_plot", "ab_plot", "wright_plot",
                 "guttman_plot", "distractor_plot", "guess_plot", "test_fit_curve_plot", "catfit_plot",
                 "modal_plot")) {
    key  <- paste0(".", name)
    draw <- paste0(".draw_", name)
    stopifnot(is.function(methods[[key]]))
    methods[[draw]] <- methods[[key]]
    methods[[key]]  <- eval(parse(text = sprintf(
      "function(...) private$.withTimer(function() private$%s(...))", draw)))
  }
  stopifnot(is.function(methods[[".run"]]))
  methods[[".runMain"]] <- methods[[".run"]]
  methods[[".run"]] <- function() {
    private$.runMain()
    try(private$.tidyTables(), silent = TRUE)
    invisible()
  }
  IRTDIFClass$private_methods <- methods
})
