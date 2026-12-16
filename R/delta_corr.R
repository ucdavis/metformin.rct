#' @title Fit and Plot Delta Regression Models
#' @export

delta_corr <- function(
    dataset,
    var1,
    var2,
    var1_label,
    var2_label,
    var2_short_label,
    covars,
    site_var = "Site",
    outlier_sd = 3.5,
    x_mult = 1.05, y_mult = 1.25,
    expand_mult = c(0.05, 0.1),
    annotation_size = 3,
    legend_title_size = 9,
    legend_size = 8,
    r2_type = "r.squared",
    annotation_labeled = FALSE
) {
  # cheeck  r2 arg
  if (!(r2_type %in%  c("r.squared", "adj.r.squared"))) {
    stop(
      "r2_type must be 'r.squared' or 'adj.r.squared'"
    )
  }

  # store numeric covars to center
  numeric_covars <- covars[
    sapply(covars, function(x) class(dataset[[x]]) == "numeric")
  ]

  # calculate deltas, reduce data to single row per subj, and center covars
  dataset_delta <- dataset |>
    # remove visit 2
    dplyr::filter(
      redcap_event_name != "Week 8 Visit (Visit 2)"
    ) |>
    # remove patients that do not have visits 1 & 3
    # including them will throw an error during diff()
    dplyr::mutate(
      N = dplyr::n(),
      .by = fxs_sts_id
    ) |>
    dplyr::filter(
      N == 2
    ) |>
    # calculate diff for var1, var2
    dplyr::mutate(
      dplyr::across(
        .cols = dplyr::all_of(c(var1, var2)),
        ~ diff(.x)
      ),
      .by = fxs_sts_id
    ) |>
    # reduce data to id and variables for regression
    dplyr::select(
      fxs_sts_id, Site, Treatment, dplyr::all_of(c(covars, var1, var2))
    ) |>
    # select single row for each subj (both rows should be the same)
    dplyr::slice_head(n = 1, by = fxs_sts_id) |>
    # center covariates
    dplyr::mutate(
      dplyr::across(
        .cols = dplyr::all_of(numeric_covars),
        ~ .x - mean(.x, na.rm = TRUE)
      )
    )

  # check for outliers and exclude
  var1_pos_outlier <- mean(dataset_delta[[var1]], na.rm = TRUE) +
    outlier_sd * sd(dataset_delta[[var1]], na.rm = TRUE)
  var1_neg_outlier <- mean(dataset_delta[[var1]], na.rm = TRUE) -
    outlier_sd * sd(dataset_delta[[var1]], na.rm = TRUE)

  var2_pos_outlier <- mean(dataset_delta[[var2]], na.rm = TRUE) +
    outlier_sd * sd(dataset_delta[[var2]], na.rm = TRUE)
  var2_neg_outlier <- mean(dataset_delta[[var2]], na.rm = TRUE) -
    outlier_sd * sd(dataset_delta[[var2]], na.rm = TRUE)

  dataset_delta <- dataset_delta |>
    dplyr::filter(
      !(
        (!!dplyr::sym(var1) < var1_neg_outlier | !!dplyr::sym(var1) > var1_pos_outlier) |
          (!!dplyr::sym(var2) < var2_neg_outlier | !!dplyr::sym(var2) > var2_pos_outlier)
      )
    )

  # convert vars and covars into regression formula
  my_formula <- paste0(
    var1, " ~ ",
    paste(
      c(var2, "Treatment", covars, site_var),
      collapse = " + "
    ),
    " + ", var2, " * Treatment"
  ) |>
    as.formula()
  # fit regression model
  delta_lm <- lm(my_formula, data = dataset_delta)

  model_coefs <- summary(delta_lm)$coefficients
  interaction_term <- glue::glue("{var2}:TreatmentMetformin")

  trends <- emmeans::emtrends(delta_lm, spec = "Treatment", var = var2)
  trends_df <- emmeans::test(trends)
  var2_trend <- glue::glue("{var2}.trend")


  p_trend <- trends_df[trends_df$Treatment == 'Placebo',][[var2_trend]] |> round(2)
  m_trend <- trends_df[trends_df$Treatment == 'Metformin',][[var2_trend]] |> round(2)

  p_pval <- trends_df[trends_df$Treatment == 'Placebo', 'p.value'] |> round(3) |> format(nsmall = 3)
  m_pval <- trends_df[trends_df$Treatment == 'Metformin', 'p.value'] |> round(3) |> format(nsmall = 3)

  styled_p_pval <- ifelse(
    p_pval == "0.000",
    "p < 0.001",
    paste0("p = ", p_pval)
  )
  styled_m_pval <- ifelse(
    m_pval == "0.000",
    "p < 0.001",
    paste0("p = ", m_pval)
  )

  n_obs <- nobs(delta_lm)
  n_obs_met <- delta_lm$model |>
    dplyr::filter(Treatment == "Metformin") |>
    nrow()
  n_obs_p <- delta_lm$model |>
    dplyr::filter(Treatment == "Placebo") |>
    nrow()

  model_annotation <- glue::glue(
    "&beta;<sub>P</sub> = {p_trend}, {styled_p_pval}\n
    &beta;<sub>Met</sub> = {m_trend}, {styled_m_pval}\n
    R<sup>2</sup> = {summary(delta_lm)[[r2_type]] |> round(2)}\n
    n<sub>Met</sub> = {n_obs_met}, n<sub>P</sub> = {n_obs_p}"
  )




  fig <- sjPlot::plot_model(
    delta_lm,
    type = "int",
    terms = var2,
    show.data = TRUE,
    show.p = TRUE,
    show.values = TRUE,
    jitter = 0.01,
    axis.title = c(var2_label, var1_label),
    colors = c("blue", "red"),
    ci.lvl = NA
  ) +
    ggplot2::annotate(
      ggtext::GeomRichtext,
      x = min(dataset_delta[[var2]], na.rm = TRUE) * x_mult,
      y = max(dataset_delta[[var1]], na.rm = TRUE) * y_mult,
      label = model_annotation,
      fill = NA, label.color = NA,
      hjust = 0,
      vjust = 1,
      size = annotation_size
    ) +
    ggplot2::scale_x_continuous(
      expand = ggplot2::expansion(mult = expand_mult)
    ) +
    ggplot2::theme_classic() +
    ggplot2::theme(
      plot.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(size = legend_size),
      legend.title = ggplot2::element_text(size = legend_title_size),
      legend.position = "inside",
      legend.position.inside = c(1, 1),
      legend.justification.inside = c(1, 1)
    )

  to_return <- list(
    "Model" = delta_lm,
    "Plot" =  fig
  )

  return(to_return)
}
