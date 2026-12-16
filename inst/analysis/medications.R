### compare proportion using anxiety/ADHD meds ###
devtools::load_all()

med_data <- openxlsx::read.xlsx(
  "./data-ext/Metformin All Medications UCD + EDM + Montr, all med data_06232025.xlsx"
)

analytic_ids <- metformin::met_analytic |>
  dplyr::select(fxs_sts_id, rand_code) |>
  dplyr::filter(rand_code != "") |>
  unique()

med_data_analytic <- med_data |>
  dplyr::mutate(
    rand_code = dplyr::if_else(
      condition = is.na(rand_code),
      true = `Participant.ID.#`,
      false = rand_code
    )
  ) |>
  dplyr::filter(rand_code %in% c(analytic_ids$fxs_sts_id, analytic_ids$rand_code)) |>
  dplyr::rename(adhd = `On.ADHD.Medication?`,
                anxiety = Anxiety.Medication) |>
  dplyr::select(rand_code, Treatment:anxiety) |>
  # dplyr::left_join(
  #   x = _,
  #   y = metformin::met_analytic |>
  #     dplyr::filter(redcap_event_name == "Baseline Visit (Visit 1)") |>
  #     dplyr::mutate(
  #       combo_id = dplyr::if_else(
  #         condition = stringr::str_detect(string = fxs_sts_id, pattern = "^FXSMET"),
  #         true = fxs_sts_id,
  #         false = rand_code
  #       )
  #     ) |>
  #     dplyr::select(combo_id, Treatment) |>
  #     dplyr::rename(Tx = Treatment),
  #   by = c("rand_code" = "combo_id")
  # ) |>
  dplyr::mutate(
    dplyr::across(
      .cols = c(adhd, anxiety),
      ~ dplyr::if_else(
        condition = .x == "Maybe??",
        true = "Yes",
        false = .x |> trimws()
      )
    ),
    dplyr::across(
      .cols = c(psychoanaleptic:`vitamin/supplements`),
      ~ .x |> as.numeric()
    ),
    dplyr::across(
      .cols = c(psychoanaleptic:`vitamin/supplements`),
      ~ dplyr::if_else(is.na(.x), 0, .x)
    ),
    `adhd & anxiety` = dplyr::if_else(
      condition = adhd == "Yes" & anxiety == "Yes",
      true = "Yes",
      false = "No"
    ),
    Treatment = dplyr::case_when(
      rand_code == "1-040" ~ "Metformin",
      rand_code == "1-035" ~ "Placebo",
      .default = Treatment
    )
  )


gtsummary::tbl_summary(
  data = med_data_analytic,
  by = Treatment,
  include = c(psychoanaleptic:`adhd & anxiety`),
  missing_text = "Missing"
) |>
  gtsummary::add_overall() |>
  gtsummary::add_p(
    test = gtsummary::everything() ~ "fisher.test",
    pvalue_fun = \(x) format(
      x,
      digits = 3,
      scientific = FALSE,
      trim = TRUE
    )
  ) |>
  # gtsummary::separate_p_footnotes() |>
  gtsummary::as_hux_xlsx(file = "./data-ext/medication_comparison_exact-p.xlsx")
