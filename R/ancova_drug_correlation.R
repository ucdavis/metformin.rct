#' @export
ancova_drug_corr <- function(
    obj,
    drug_data,
    outcome_label,
    dose_var = "max_dose_kg",
    dose_label = "Max dose (mg/kg)",
    strata_var = "age_group",
    strata_label = "Age Group",
    point_size = 2,
    line_size = 1.25,
    legend_size = 4,
    base_size = 11,
    annotation_size = 11,
    y_mult = 1.15) {
  # extract age*treatment intrxn model from result obj and get predictions #
  pred_data <- obj$model |>
    dplyr::mutate(
      prediction = predict(obj, type = "response")
    )
  # restrict to Metformin Group #
  met_data <- pred_data |> dplyr::filter(Treatment == "Metformin")
  # merge dose data with predicted values #
  met_dose_data <- met_data |>
    dplyr::left_join(drug_merge_data)
  # fit predicted ~ dose linear regression #
  # set up formula
  drug_formula <- glue::glue(
    "prediction ~ {dose_var}"
  ) |>
    as.formula()
  # fit model
  dose_fit <- lm(drug_formula, data = met_dose_data)
  # get dose slope #
  overall_annotaiton = glue::glue(
    "Overall: &beta;<sub>dose</sub> = ",
    "{round(dose_fit$coefficients[2], 2) |> format(nsmall = 2)} ",
    "({round(summary(dose_fit)$coefficients[2, 2], 2) |> format(nsmall = 2)}), ",
    "p = {round(summary(dose_fit)$coefficients[2, 4], 3) |> format(nsmall = 3)}"
  )
  # extract data to plot overall line to interaction graph #
  overall_data <- get_predicted_data(
    model = dose_fit,
    type = "eff",
    terms = dose_var,
    show.data = TRUE,
    ci.lvl = NA,
    jitter = 0.2
  )
  # fit predicted ~ dose + strata + dose*strata linear regression #
  # set up formula
  intrxn_formula <- glue::glue(
    "prediction ~ {dose_var} + {strata_var} + {dose_var}*{strata_var}"
  ) |>
    as.formula()
  # fit model
  dose_intrxn_fit <- lm(intrxn_formula, data = met_dose_data)
  # get dose slope for each strata #
  slopes <- emmeans::emtrends(
    dose_intrxn_fit, specs = strata_var , var = dose_var
  ) |>
    summary(infer = TRUE) |>
    dplyr::mutate(
      slope = glue::glue(
        "{.data[[strata_var]]}: &beta;<sub>dose</sub> = ",
        "{round(.data$max_dose_kg.trend, 2) |> format(nsmall = 2)} ",
        "({round(.data$SE, 2) |> format(nsmall = 2)}), ",
        "p = {round(.data$p.value, 3) |> format(nsmall = 3)}")
    ) |>
    dplyr::select(slope)

  slope_annotation <- glue::glue(
    "{slopes[1, ]}<br>{slopes[2,]}<br>{overall_annotaiton}"
  )
  # plot regression line #
  intrxn_data <- get_predicted_data(
    model = dose_intrxn_fit,
    type = "eff",
    terms = c(dose_var, strata_var),
    show.data = TRUE,
    ci.lvl = NA,
    jitter = 0.2
  )

  new_levels <- c(
    levels(met_dose_data[[strata_var]]),
    "Overall"
  )
  # combine data #
  point_data <- intrxn_data@data[[1]] |>
    dplyr::mutate(
      strata = dplyr::case_when(
        group == 1 ~ levels(met_dose_data[[strata_var]])[1],
        group == 2 ~ levels(met_dose_data[[strata_var]])[2]
      ) |>
        factor(
          levels = new_levels
        )
    )
  line_data <- dplyr::bind_rows(
    intrxn_data@data[[2]] |>
      dplyr::mutate(
        strata = dplyr::case_when(
          group == 1 ~ levels(met_dose_data[[strata_var]])[1],
          group == 2 ~ levels(met_dose_data[[strata_var]])[2]
        )
      ),
    overall_data@data[[2]] |>
      dplyr::mutate(strata = "Overall")
  ) |>
    dplyr::mutate(
      strata = factor(strata, levels = new_levels)
    )

  point_data |>
    ggplot2::ggplot() +
    ggplot2::aes(x = x, y = y, group = strata, color = strata, shape = strata) +
    # put annotations down as the base layer, should let point lie above it
    ggplot2::annotate(
      ggtext::GeomRichtext,
      x = min(c(point_data$x, line_data$x)), y = max(point_data$y) * y_mult,
      label = slope_annotation,
      hjust = 0, vjust = 1,
      size = annotation_size / 2.845276,
      label.colour = NA
    ) +
    ggplot2::geom_point(size = point_size) +
    ggplot2::geom_line(
      ggplot2::aes(x = x, y = y, group = strata, color = strata),
      linewidth = line_size,
      data = line_data
    ) +
    ggplot2::labs(
      x = dose_label,
      y = glue::glue("Change in {outcome_label}"),
      color = strata_label,
      shape = strata_label
    ) +
    ggplot2::guides(
      color = ggplot2::guide_legend(override.aes = list(size = legend_size))
    ) +
    ggplot2::theme_bw(base_size = base_size)
}


#' @noRd
get_predicted_data <- function(label, ...) {
  # fit model using sjPlot::plot_model
  p <- sjPlot::plot_model(...)
  # extract information from returned ggplot object
  p_build <- ggplot2::ggplot_build(p)

  p_build
}
