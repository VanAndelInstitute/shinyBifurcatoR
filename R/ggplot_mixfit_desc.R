#' uses mixR to plot most likely mixture fit based on provided family
#'
#' @description A utility function for plotting descriptive data.
#'
#' @param x vector of data to be passed to mixR
#' @param family one of normal, lnorm, weibull, gamma
#'
#' @noRd
#'
#' @import ggplot2 ggtext mixR
#'
ggplot_mixfit_desc <- function(x, family = "normal", color) {
  x <- as.numeric(unlist(x))

  # lnorm, weibull, and gamma all require strictly positive support. Zeros
  # (or negative values) can destabilize or outright break the fit (e.g.
  # log(0) = -Inf for lnorm), so check for that up front instead of letting
  # an unstable fit fail unpredictably.
  positive_support_families <- c("lnorm", "weibull", "gamma")
  if (family %in% positive_support_families && any(x[!is.na(x)] <= 0)) {
    fam_label <- ifelse(family == "lnorm", "log normal", family)
    return(
      ggplot() +
        ggtitle(paste0(fam_label, ": requires values > 0")) +
        coord_cartesian(clip = "off")
    )
  }

  # mixR::select() seeds its EM fit with a k-means step that isn't seeded,
  # so it can succeed once and fail on a later, identical call. Call it
  # exactly once here and reuse the result, instead of re-calling it
  # (unprotected) to pull out equal.var/ncomp/best.
  sel <- try(mixR::select(x = x, ncomp = c(1, 2), family = family), silent = TRUE)

  if (!inherits(sel, "try-error")) {
    best_idx <- sel$best == "*"
    ncomp_best <- sel$ncomp[best_idx]
    var_eq <- sel$equal.var[best_idx]

    # The mixfit() call is a second, independent fit and can fail on its
    # own (same underlying nondeterminism), so it needs its own guard.
    params <- try(
      mixR::mixfit(x = x, ncomp = ncomp_best, family = family, ev = I(var_eq == "Y")),
      silent = TRUE
    )
  } else {
    params <- sel
  }

  if (inherits(params, "try-error")) {
    plot.df <- ggplot() +
      ggtitle(paste0(family, ": Unable to fit")) +
      coord_cartesian(clip = "off")

    return(plot.df)
  }

  plot.df <- plot(
    params,
    add_hist = FALSE,
    add_legend = FALSE,
    trans = 1
  ) +
    theme_classic(11) +
    theme(legend.position = "none")

  fam <- ifelse(family == "lnorm", "log normal", family)

  if (ncomp_best == 1) {
    plot.df <- plot.df +
      scale_fill_manual(values = color) +
      labs(title = fam) +
      annotate(
        geom = "text",
        x = params$mu,
        y = 1.25 * layer_scales(plot.df)$y$range$range[2],
        label = paste0(round(params$mu, 2), " (", round(params$sd, 2), ")"),
        color = color
      ) +
      theme(legend.position = "none", plot.title = element_markdown(size = 8))
  } else {
    pal <- colorRampPalette(c("white", color))(3)[2:3]

    plot.df <- plot.df +
      scale_fill_manual(values = pal) +
      theme_classic(11) +
      labs(title = fam) +
      annotate(
        geom = "text",
        x = params$mu[1],
        y = 1.25 * layer_scales(plot.df)$y$range$range[2],
        label = paste0(round(params$mu[1], 2), " (", round(params$sd[1], 2), ")"),
        hjust = 0.8,
        color = pal[1]
      ) +
      annotate(
        geom = "text",
        x = params$mu[2],
        y = 1.25 * layer_scales(plot.df)$y$range$range[2],
        label = paste0(round(params$mu[2], 2), " (", round(params$sd[2], 2), ")"),
        hjust = 0.2,
        color = pal[2]
      ) +
      theme(legend.position = "none", plot.title = element_markdown(size = 8))
  }

  plot.df
}
