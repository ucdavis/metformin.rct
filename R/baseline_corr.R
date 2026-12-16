#' @title Fit and Plot Baseline Regression Models
#' @export

baseline_corr <- function(
    dataset,
    var1, var2,
    var1_label, var2_label, var2_short_label,
    covars,
    site_var = "Site",
    x_mult = 1, y_mult = 1.25,
    expand_mult = c(0.05, 0.1),
    r2_type = "r.squared",
    annotation_labeled = FALSE,
    base_size = getOption("metformin.baseline_corr.base_size", 11),
    annotation_size = getOption("metformin.baseline_corr.annotation_size", 11),
    x_title_width = getOption("metformin.baseline_corr.x_title_width", Inf)
) {

  if (!(r2_type %in%  c("r.squared", "adj.r.squared"))) {
    stop(
      "r2_type must be 'r.squared' or 'adj.r.squared'"
    )
  }

  if (is.finite(x_title_width)) {
    var2_label <- stringr::str_wrap(var2_label, width = x_title_width)
  }

  # unpack var and covars
  my_formula <- paste0(
    var1, " ~ ",
    paste(
      c(var2, covars, site_var),
      collapse = " + "
    )
  ) |>
    as.formula()
  # fit regression model
  base_lm <- lm(my_formula, data = dataset)

  model_coefs <- summary(base_lm)$coefficients

  p_val <- model_coefs[var2, 'Pr(>|t|)'] |> round(2)

  styled_pval <- ifelse(
    p_val == 0,
    "p < 0.001",
    paste0("p = ", p_val)
  )

  if (annotation_labeled) {
    model_annotation <- glue::glue(
      "&beta;<sub>{var2_short_label}</sub> = {model_coefs[var2, 'Estimate'] |> round(2)}, {styled_pval}\n
      R<sup>2</sup> = {summary(base_lm)[[r2_type]] |> round(2)}"
    )
  } else {
    model_annotation <- glue::glue(
      "&beta; = {model_coefs[var2, 'Estimate'] |> round(2)}, {styled_pval}\n
      R<sup>2</sup> = {summary(base_lm)[[r2_type]] |> round(2)}"
    )
  }

  # add n to model_annotation : added 12/3/2026
  n_obs <- nobs(base_lm)
  model_annotation <- glue::glue(
    "{model_annotation}, n = {n_obs}"
  )




  fig <- sjPlot::plot_model(
    base_lm,
    type = "emm",
    terms = var2,
    show.data = TRUE,
    show.p = TRUE,
    show.values = TRUE,
    jitter = 0.01,
    axis.title = c(var2_label, var1_label)
  ) +
    ggplot2::annotate(
      ggtext::GeomRichtext,
      x = min(dataset[[var2]], na.rm = TRUE) * x_mult,
      y = max(dataset[[var1]], na.rm = TRUE) * y_mult,
      label = model_annotation,
      fill = NA, label.color = NA,
      size = annotation_size / 2.845276,
      hjust = 0,
      vjust = 1
    ) +
    ggplot2::scale_x_continuous(
      expand = ggplot2::expansion(mult = expand_mult)
    ) +
    ggplot2::theme_classic(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_blank()
    )

  fig_no_y <- fig +
    ggplot2::labs(y = NULL)

  to_return <- list(
    "Model" = base_lm,
    "Plot" =  fig,
    "Plot2" = fig_no_y
  )

  return(to_return)
}
