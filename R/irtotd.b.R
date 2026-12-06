IRTOTDClass <- R6::R6Class(
  "IRTOTDClass",
  inherit = IRTOTDBase,
  private = jamirtMerge(jamirtSharedPrivate, jamirtAppPrivate, list(
    .init = function() {
      if (is.function(private$.appInit))
        private$.appInit()
    },

    .postInit = function() {
      try(private$.dropStaleModel(), silent = TRUE)
      private$.dedupTitles()
    },

    .otaControl = function() {
      rows <- self$options$ota_ctrl
      get <- function(k) vapply(rows, function(r) private$.appNum(r[[k]]), 0)
      if (!length(rows)) return(list(ratio = numeric(), position = numeric()))
      list(ratio = get("info"), position = get("pos"))
    },

    .otaLevels = function() {
      o <- self$options
      lv <- numeric()
      if (isTRUE(o$ota_range)) {
        from <- private$.appNum(o$ota_rfrom); to <- private$.appNum(o$ota_rto); step <- private$.appNum(o$ota_rstep)
        if (!all(is.finite(c(from, to, step))) || step <= 0 || to < from)
          return(list(problem = "The range of the table needs a lowest value, a highest value above it and a positive step."))
        if ((to - from) / step > 500)
          return(list(problem = "The range of the table has more than 500 levels: raise the step."))
        lv <- c(lv, seq(from, to, by = step))
      }
      custom <- if (isTRUE(o$ota_levels)) sort(unique(round(stats::na.omit(vapply(o$ota_lev, private$.appNum, 0)), 8))) else numeric()
      list(levels = sort(unique(round(c(lv, custom), 8))), custom = custom)
    },

    .otaPeakMax = function() {
      m <- private$.appNum(self$options$ota_peak_max)
      if (!is.finite(m) || m == 0) return(list(given = FALSE, max = NA_real_, ok = TRUE))
      list(given = TRUE, max = m, ok = is.finite(m) && m > 1)
    },

    .otaBell = function(x, peak, spread, pm) {
      g <- exp(-(x - peak)^2 / (2 * spread^2))
      if (pm$given) 1 + (pm$max - 1) * g else g
    },

    .otaShapeOnly = function() {
      o <- self$options
      shape <- as.character(o$ota_shape)
      absolute <- identical(as.character(o$ota_method), "minimax")
      if (!shape %in% c("peak", "custom"))
        return(NULL)
      score <- identical(as.character(o$ota_scale), "score")
      range <- if (score) {
        len <- private$.appNum(o$ota_length)
        if (!is.finite(len) || len < 1) return(NULL)
        c(0, len)
      } else if (identical(as.character(o$plot_range), "fixed")) {
        r <- c(private$.appNum(o$plot_theta_l), private$.appNum(o$plot_theta_u))
        if (all(is.finite(r)) && r[2] > r[1]) r else c(-4, 4)
      } else c(-4, 4)
      grid <- seq(range[1], range[2], length.out = 121L)
      if (!score && isTRUE(tryCatch(private$.unipolar(), error = function(e) FALSE))) grid <- grid[grid > 0]
      if (!length(grid)) return(NULL)
      if (identical(shape, "peak")) {
        peak <- private$.appNum(o$ota_peak); spread <- private$.appNum(o$ota_peak_sd)
        if (!is.finite(peak) || !is.finite(spread) || spread <= 0) return(NULL)
        pm <- private$.otaPeakMax()
        if (!pm$ok || (absolute && !pm$given)) return(NULL)
        return(list(x = grid, tif = NULL, pool = NULL, target_x = grid, target_y = private$.otaBell(grid, peak, spread, pm), points = FALSE,
                    marks = numeric(), scale = if (score) "score" else "theta", relative = TRUE, absolute = absolute))
      }
      ctrl <- private$.otaControl()
      if (length(ctrl$ratio) < 2L) return(NULL)
      if (anyNA(ctrl$ratio) || anyNA(ctrl$position) || any(ctrl$ratio < 0) || sum(ctrl$ratio) <= 0 || anyDuplicated(ctrl$position)) return(NULL)
      ord <- order(ctrl$position)
      list(x = grid, tif = NULL, pool = NULL, target_x = ctrl$position[ord], target_y = if (absolute) ctrl$ratio[ord] else ctrl$ratio[ord] / max(ctrl$ratio), points = TRUE,
           marks = numeric(), scale = if (score) "score" else "theta", relative = TRUE, absolute = absolute)
    },

    .run = function() {
      self$results$ota_tif_plot$setState(tryCatch(private$.otaShapeOnly(), error = function(e) NULL))
      if (!private$.itemsReady())
        return()
      o <- self$options
      res <- self$results
      len <- private$.appNum(o$ota_length)
      if (!is.finite(len) || len < 1) {
        private$.appMessage(NULL)
        return()
      }
      private$.dropStaleModel()
      fit <- private$.getModel()
      private$.appMessage(NULL)
      if (!identical(fit$status, "ok")) {
        private$.appMessage(private$.appFitText(fit))
        return()
      }
      model <- fit$model
      n <- mirt::extract.mirt(model, "nitems")
      if (len < 1 || len != round(len) || len > n) {
        private$.appMessage(sprintf("The target test length must be a whole number from 1 to the number of items (%d).", n))
        return()
      }
      shape <- as.character(o$ota_shape)
      if (!shape %in% c("peak", "custom")) {
        private$.appMessage("Choose the shape of the information curve: a peak with its standard deviation, or a custom shape.")
        return()
      }
      scale <- if (identical(as.character(o$ota_scale), "score")) "score" else "theta"
      map <- NULL
      if (identical(scale, "score")) {
        map <- appScoreMap(model, len)
        if (is.null(map)) {
          private$.appMessage("The expected score scale needs an expected score that increases with the ability: use the latent ability scale with this model.")
          return()
        }
      }
      range <- private$.plotRange(draw = FALSE)
      if (is.null(range)) {
        private$.appMessage("The lower limit of the latent distribution range for plots (Model options) must be smaller than the upper limit.")
        return()
      }
      method <- as.character(o$ota_method)
      objective <- c(maxinfo = "average", maximin = "maximin", minimax = "minimax")[[method]]
      toScore <- function(theta) if (is.null(map)) theta else map$toScore(theta)
      unit <- if (identical(scale, "score")) "expected score" else "ability"
      absolute <- identical(method, "minimax")

      if (identical(shape, "peak")) {
        peak <- private$.appNum(o$ota_peak); spread <- private$.appNum(o$ota_peak_sd)
        if (!is.finite(peak) || !is.finite(spread) || spread <= 0) {
          private$.appMessage("Give the peak of the curve and its standard deviation (a positive number).")
          return()
        }
        pm <- private$.otaPeakMax()
        if (absolute && !pm$given) {
          private$.appMessage("Minimax: give the absolute information at the peak.")
          return()
        }
        if (!pm$ok) {
          private$.appMessage(if (absolute) "The absolute information at the peak must be a number above 1 (the curve is 1 far from the peak)."
                              else "The relative information at the peak must be above 1 (the curve is 1 far from the peak), or 0 to leave it out.")
          return()
        }
        theta <- seq(range[1], range[2], length.out = 61L)
        theta <- theta[is.finite(toScore(theta))]
        bell <- function(th) private$.otaBell(toScore(th), peak, spread, pm)
        rel <- bell(theta)
        if (!any(rel > 1e-8)) {
          private$.appMessage("The peak of the curve is outside the range of the plots: it has no information anywhere in the range.")
          return()
        }
        curve_at <- function(th, height) height * bell(th)
        control <- NULL
      } else {
        ctrl <- private$.otaControl()
        if (length(ctrl$ratio) < 2L) {
          private$.appMessage("Add at least two control points of the custom shape.")
          return()
        }
        if (anyNA(ctrl$ratio) || anyNA(ctrl$position)) {
          private$.appMessage(if (absolute) "Fill in the absolute information and the position of every control point." else "Fill in the relative information and the position of every control point.")
          return()
        }
        if (any(ctrl$ratio < 0) || sum(ctrl$ratio) <= 0) {
          private$.appMessage(if (absolute) "The absolute information of the control points cannot be negative, and at least one must be positive." else "The relative information of the control points cannot be negative, and at least one must be positive.")
          return()
        }
        if (anyDuplicated(ctrl$position)) {
          private$.appMessage("Two control points have the same position.")
          return()
        }
        pos <- ctrl$position
        theta <- if (is.null(map)) pos else map$toTheta(pos)
        if (anyNA(theta)) {
          rng <- range(map$score[map$score > min(map$score) & map$score < max(map$score)])
          private$.appMessage(sprintf("A control point is outside the expected scores that the test can have (%s to %s).",
                                      private$.appFmt(rng[1], 2), private$.appFmt(rng[2], 2)))
          return()
        }
        if (private$.unipolar() && any(theta <= 0)) {
          private$.appMessage("The unipolar log-logistic model needs positive abilities: give positive control points.")
          return()
        }
        ord <- order(theta)
        theta <- theta[ord]; rel <- ctrl$ratio[ord]; pos <- pos[ord]
        curve_at <- function(th, height) {
          x <- toScore(th)
          stats::approx(pos, height * rel, xout = x, rule = 1)$y
        }
        control <- list(position = pos, ratio = rel)
      }

      if (!requireNamespace("Rglpk", quietly = TRUE)) {
        private$.appMessage("The package Rglpk (the solver GLPK) is needed to assemble the test and is not installed.")
        return()
      }
      info <- tryCatch(appInfoMatrix(model, theta), error = function(e) e)
      if (inherits(info, "error")) {
        private$.appMessage(paste0("The information of the items could not be computed: ", conditionMessage(info)))
        return()
      }
      mm <- if (!absolute)
        tryCatch(appAssemble(info, as.integer(len), "maximin", weights = rel, shape = rel), error = function(e) e) else NULL
      if (inherits(mm, "error")) {
        private$.appMessage(paste0("The test could not be assembled: ", conditionMessage(mm)))
        return()
      }
      asm <- if (absolute)
        tryCatch(appAssemble(info, as.integer(len), "minimax", target = rel, weights = rel, shape = rel), error = function(e) e)
      else if (identical(method, "maximin")) mm
      else tryCatch(appAssemble(info, as.integer(len), objective, weights = rel, shape = rel), error = function(e) e)
      if (inherits(asm, "error")) {
        private$.appMessage(paste0("The test could not be assembled: ", conditionMessage(asm)))
        return()
      }

      tif_points <- as.numeric(colSums(info[asm$index, , drop = FALSE]))
      fit_height <- sum(rel * tif_points) / sum(rel^2)
      y_star <- if (!is.null(mm)) mm$height else NA_real_
      height <- if (absolute) 1 else if (is.finite(y_star)) y_star else fit_height

      mean_info <- as.numeric(info[asm$index, , drop = FALSE] %*% (rel / sum(rel)))
      sel <- lapply(seq_along(asm$selected), function(i) list(n = i, item = asm$selected[i], info = mean_info[i]))
      private$.appRows(res$otaSelected, sel)

      target_points <- height * rel
      row <- switch(method,
        maximin = list(name = "Minimum selected to target ratio", value = min((tif_points / target_points)[target_points > 0])),
        minimax = list(name = "Maximum selected - target deviation", value = max(abs(tif_points - target_points))),
        list(name = "Weighted mean information", value = sum(rel * tif_points) / sum(rel)))
      private$.appRows(res$otaFit, list(row))

      lv <- private$.otaLevels()
      res$otaTif$getColumn("level")$setTitle(if (identical(scale, "score")) "Expected score" else "Ability")
      lines <- NULL
      if (!is.null(lv$problem)) {
        private$.appRows(res$otaTif, list())
        res$otaTif$setNote("levels", lv$problem)
      } else {
        levels <- lv$levels
        th <- if (is.null(map)) levels else map$toTheta(levels)
        if (private$.unipolar()) th[th <= 0] <- NA_real_
        keep <- is.finite(th)
        dropped <- sum(!keep)
        levels <- levels[keep]; th <- th[keep]
        if (length(th) > 0) {
          full <- tryCatch(appInfoMatrix(model, th), error = function(e) NULL)
          if (!is.null(full)) {
            test <- as.numeric(colSums(full[asm$index, , drop = FALSE]))
            bank <- as.numeric(colSums(full))
            pool <- as.numeric(colMeans(full)) * len
            want <- curve_at(th, height)
            private$.appRows(res$otaTif, lapply(seq_along(th), function(j)
              list(level = levels[j], test = test[j], bank = bank[j], pool = pool[j], target = want[j])))
          }
        } else {
          private$.appRows(res$otaTif, list())
        }
        res$otaTif$setNote("levels", if (length(levels) == 0L && dropped == 0L)
          "Tick the range or the select levels to list the information of the test at the levels you choose."
          else if (dropped > 0L) sprintf("%d level%s outside the %s of the test left out.", dropped, if (dropped == 1L) "" else "s",
                                         if (identical(scale, "score")) "range of the expected scores" else "range of the abilities"))
        lines <- lv$custom
      }
      grid <- seq(range[1], range[2], length.out = 121L)
      if (private$.unipolar()) grid <- grid[grid > 0]
      grid <- grid[is.finite(toScore(grid))]
      full <- tryCatch(appInfoMatrix(model, grid), error = function(e) NULL)
      if (is.null(full)) return()
      x <- toScore(grid)
      target_x <- target_y <- NULL
      if (is.null(control)) {
        target_x <- x; target_y <- curve_at(grid, height)
      } else {
        target_x <- control$position; target_y <- height * control$ratio
      }
      marks <- if (length(lines)) lines[lines >= min(x) & lines <= max(x)] else numeric()
      res$ota_tif_plot$setState(list(x = x, tif = as.numeric(colSums(full[asm$index, , drop = FALSE])), pool = as.numeric(colMeans(full)) * len,
                                     target_x = target_x, target_y = target_y, height = height, points = !is.null(control), marks = marks,
                                     scale = scale, relative = FALSE, absolute = absolute))
    },

    .ota_tif_plot = function(image, ...) {
      d <- private$.stateOf(image)
      if (is.null(d)) return(FALSE)
      if (!private$.needPackages("ggplot2")) return(TRUE)
      cols <- stats::setNames(private$.ggPalette(4L), c("test", "pool", "target", "marks"))
      xlab <- if (identical(d$scale, "score")) "Expected score" else quote(theta)
      if (isTRUE(d$relative)) {
        lab <- "Target information"
        t <- data.frame(x = d$target_x, y = d$target_y, key = lab)
        p <- ggplot2::ggplot(t, ggplot2::aes(x, y, colour = key, linetype = key)) + ggplot2::geom_line(linewidth = 0.9)
        if (isTRUE(d$points)) p <- p + ggplot2::geom_point(shape = 21, fill = "white", size = 2.6, show.legend = FALSE)
        p <- p + ggplot2::scale_colour_manual(name = "Information function", values = stats::setNames(cols[["target"]], lab)) +
          ggplot2::scale_linetype_manual(name = "Information function", values = stats::setNames("dashed", lab)) +
          ggplot2::coord_cartesian(ylim = c(0, 1.05 * max(1, d$target_y, na.rm = TRUE))) +
          ggplot2::labs(x = xlab, y = "jamirtR") +
          private$.ggTheme(legend = TRUE)
        return(private$.ggDraw(p))
      }
      h <- if (is.finite(d$height) && d$height > 0) d$height else 1
      keys <- c(test = "Selected test", pool = "Scaled pool average", target = "Target information")
      lines <- rbind(data.frame(x = d$x, y = d$tif, key = keys[["test"]]), data.frame(x = d$x, y = d$pool, key = keys[["pool"]]))
      if (!is.null(d$target_y)) lines <- rbind(lines, data.frame(x = d$target_x, y = d$target_y, key = keys[["target"]]))
      lines$key <- factor(lines$key, levels = unname(keys))
      shown <- levels(droplevels(lines$key))
      p <- ggplot2::ggplot(lines, ggplot2::aes(x, y, colour = key, linetype = key)) + ggplot2::geom_line(linewidth = 0.9, na.rm = TRUE)
      if (!is.null(d$target_y) && isTRUE(d$points))
        p <- p + ggplot2::geom_point(data = lines[lines$key == keys[["target"]], ], shape = 21, fill = "white", size = 2.6, show.legend = FALSE)
      if (length(d$marks))
        p <- p + ggplot2::geom_rug(data = data.frame(x = d$marks), ggplot2::aes(x = x), inherit.aes = FALSE, colour = cols[["marks"]],
                                   linewidth = 1.2, length = grid::unit(0.04, "npc"))
      p <- p + ggplot2::scale_colour_manual(name = "Information function", values = stats::setNames(unname(cols[c("test", "pool", "target")]), unname(keys))[shown], breaks = shown) +
        ggplot2::scale_linetype_manual(name = "Information function", values = stats::setNames(c("solid", "dotted", "dashed"), unname(keys))[shown], breaks = shown) +
        ggplot2::scale_y_continuous(limits = c(0, NA), expand = ggplot2::expansion(mult = c(0, 0.05)),
                                    sec.axis = ggplot2::sec_axis(~ . / h, name = "jamirtR")) +
        ggplot2::labs(x = xlab, y = private$.ggLabels$test_info) +
        private$.ggTheme(legend = TRUE) + ggplot2::theme(legend.key.width = grid::unit(2.2, "lines"),
                                                         axis.title.y.right = ggplot2::element_text(angle = 90, margin = ggplot2::margin(l = 8))) +
        ggplot2::guides(colour = ggplot2::guide_legend(title.position = "top", nrow = 2, byrow = TRUE),
                        linetype = ggplot2::guide_legend(title.position = "top", nrow = 2, byrow = TRUE))
      private$.ggDraw(p)
    }
  ))
)

jamirtFinalize(IRTOTDClass)
