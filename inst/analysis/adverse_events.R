ae_data <- readxl::read_xlsx("./data-ext/Adverse Events Metfomrin_06272025.xlsx")
# names(ae_data)
# dim(ae_data)
#
# View(ae_data)

ae <- ae_data |>
  dplyr::filter(!is.na(`System Organ Class(MedDRA)`)) |>
  dplyr::select(`System Organ Class(MedDRA)`:`Metformin Total Events EDM+Mon +UCD`) |>
  dplyr::mutate(
    `Placebo Total Subjects \r\nEDM+Mon+UCD` = dplyr::if_else(
      condition = dplyr::if_all(
        .cols = c(
          `Placebo total subjects\r\n Edmonton + Mont`,
          `Placebo total subjects\r\n UCD`
        ),
        ~ is.na(.x)
      ),
      true = NA,
      false = rowSums(
        dplyr::across(.cols = c(`Placebo total subjects\r\n Edmonton + Mont`,
                                `Placebo total subjects\r\n UCD`)),
        na.rm = TRUE
      )
    ),
    `Metformin Total Subjects \r\nEDM+Mon+UCD` = dplyr::if_else(
      condition = dplyr::if_all(
        .cols = c(
          `Metformin Total subjects\r\n Edm + Mont`,
          `Metformin Total subjects\r\nUCD`
        ),
        ~ is.na(.x)
      ),
      true = NA,
      false = rowSums(
        dplyr::across(.cols = c(`Metformin Total subjects\r\n Edm + Mont`,
                                `Metformin Total subjects\r\nUCD`)),
        na.rm = TRUE
      )
    ),
    # calculate overall AE data
    `Total Subjects` = dplyr::if_else(
      condition = dplyr::if_all(
        .cols = c(`Placebo Total Subjects \r\nEDM+Mon+UCD`,
                  `Metformin Total Subjects \r\nEDM+Mon+UCD`),
        ~ is.na(.x)
      ),
      true = NA,
      false = rowSums(
        dplyr::across(
          .cols = c(
            `Placebo Total Subjects \r\nEDM+Mon+UCD`,
            `Metformin Total Subjects \r\nEDM+Mon+UCD`
          )
        ),
        na.rm = TRUE
      )
    ),
    `Total Events` = dplyr::if_else(
      condition = dplyr::if_all(
        .cols = c(
          `Placebo Total Events EDM+Mon +UCD`,
          `Metformin Total Events EDM+Mon +UCD`
        ),
        ~ is.na(.x)
      ),
      true = NA,
      false = rowSums(
        dplyr::across(
          .cols = c(
            `Placebo Total Events EDM+Mon +UCD`,
            `Metformin Total Events EDM+Mon +UCD`
          )
        ),
        na.rm = TRUE
      )
    )
  )

n_placebo <- 59
n_metformin <- 61
#### Events ####
ae_events <- ae |>
  dplyr::select(`System Organ Class(MedDRA)`,
                `Placebo Total Events EDM+Mon +UCD`,
                `Metformin Total Events EDM+Mon +UCD`,
                `Total Events`) |>
  tidyr::pivot_longer(cols = c(`Placebo Total Events EDM+Mon +UCD`,
                               `Metformin Total Events EDM+Mon +UCD`,
                               `Total Events`),
                      names_to = "Treatment", values_to = "Events") |>
  dplyr::mutate(
    Treatment = dplyr::case_when(
      stringr::str_detect(Treatment, "Placebo") ~ "Placebo",
      stringr::str_detect(Treatment, "Metformin") ~ "Metformin",
      .default = "Overall"
    ) |>
      factor(levels = c("Placebo", "Metformin", "Overall")),
    Exposure = dplyr::case_when(
      Treatment == "Placebo" ~ (16/52) * n_placebo,
      Treatment == "Metformin" ~ (16/52) * n_metformin,
      Treatment == "Overall" ~ (16/52) * (n_placebo + n_metformin)
    ),
    IR = Events / Exposure,
    Label = glue::glue("{Treatment} (PY = {round(Exposure, 2)})")
  ) |>
  dplyr::rename(AE = `System Organ Class(MedDRA)`) |>
  dplyr::select(
    AE, Label, Events, Exposure, IR
  )

placebo_exposure <- ae_events$Exposure[1]
metformin_exposure <- ae_events$Exposure[2]

ae_events_table <- ae_events |>
  dplyr::filter(
    AE != "For investigations/Blood work, we are adding only if it was clinically significant and was a change from baseline"
  ) |>
  tidyr::pivot_wider(
    id_cols = c(AE),
    names_from = Label,
    values_from = c(Events, IR)
  ) |>
  dplyr::select(
    AE, `Events_Overall (PY = 36.92)`, `IR_Overall (PY = 36.92)`,
    `Events_Placebo (PY = 18.15)`, `IR_Placebo (PY = 18.15)`,
    `Events_Metformin (PY = 18.77)`, `IR_Metformin (PY = 18.77)`
  )

ae_events_table <- ae_events_table |>
  dplyr::mutate(
    p_value = rateratio.test::rateratio.test(
      x = c(`Events_Placebo (PY = 18.15)`, `Events_Metformin (PY = 18.77)`),
      n = c(placebo_exposure, metformin_exposure)
    )$p.value,
    .by = AE
  ) |>
  dplyr::mutate(
    FDR = p.adjust(p_value, method = "fdr")
  ) |>
  dplyr::mutate(
    dplyr::across(
      .cols = c(p_value, FDR),
      ~ .x |> round(3) |> format(nsmall = 3)
    ),
    dplyr::across(
      .cols = tidyselect::starts_with("IR_"),
      ~ .x |> round(2) |> format(nsmall = 2)
    )
  )

openxlsx::write.xlsx(
  x = ae_events_table,
  file = "./analyses/MS_Tables/AE_Events_Table_20250707.xlsx"
)

#### Subjects ####
ae_subj <- ae |>
  dplyr::select(`System Organ Class(MedDRA)`,
                `Placebo Total Subjects \r\nEDM+Mon+UCD`,
                `Metformin Total Subjects \r\nEDM+Mon+UCD`) |>
  dplyr::filter(
    !(is.na(`Placebo Total Subjects \r\nEDM+Mon+UCD`) &
        is.na(`Metformin Total Subjects \r\nEDM+Mon+UCD`))
  ) |>
  tidyr::pivot_longer(cols = c(`Placebo Total Subjects \r\nEDM+Mon+UCD`,
                               `Metformin Total Subjects \r\nEDM+Mon+UCD`),
                      names_to = "Treatment", values_to = "Subjects") |>
  dplyr::mutate(
    Treatment = dplyr::case_when(
      stringr::str_detect(Treatment, "Placebo") ~ "Placebo",
      stringr::str_detect(Treatment, "Metformin") ~ "Metformin"
    ) |>
      factor(levels = c("Placebo", "Metformin")),
    # replace missing values for a given group to 0
    Subjects = dplyr::if_else(
      condition = is.na(Subjects),
      true = 0,
      false = Subjects
    ),
    total_subjects = dplyr::case_when(
      Treatment == "Placebo" ~ 59,
      Treatment == "Metformin" ~ 61
    )
  )

outcomes_subj <- ae_subj |> dplyr::pull(`System Organ Class(MedDRA)`) |> unique()

compare_subjects <- function(dataset, symptom) {
  # subset data
  df1 <- dataset |>
    dplyr::filter(
      `System Organ Class(MedDRA)` == symptom
    )
  # create dummy data using counts in df1
  df2 <- data.frame(
    Treatment = c(
      rep(
        "Placebo",
        df1 |>
          dplyr::filter(Treatment == "Placebo") |>
          dplyr::pull(total_subjects)
      ),
      rep(
        "Metformin",
        df1 |>
          dplyr::filter(Treatment == "Metformin") |>
          dplyr::pull(total_subjects)
      )
    ) |> factor(levels = c("Placebo", "Metformin")),
    Indicator = c(
      # placebo
      rep(
        1,
        df1 |>
          dplyr::filter(Treatment == "Placebo") |>
          dplyr::pull(Subjects)
      ),
      rep(
        0,
        df1 |>
          dplyr::filter(Treatment == "Placebo") |>
          dplyr::pull(total_subjects) -
          df1 |>
          dplyr::filter(Treatment == "Placebo") |>
          dplyr::pull(Subjects)
      ),
      # metformin
      rep(
        1,
        df1 |>
          dplyr::filter(Treatment == "Metformin") |>
          dplyr::pull(Subjects)
      ),
      rep(
        0,
        df1 |>
          dplyr::filter(Treatment == "Metformin") |>
          dplyr::pull(total_subjects) -
          df1 |>
          dplyr::filter(Treatment == "Metformin") |>
          dplyr::pull(Subjects)
      )
    )
  ) |>
    dplyr::rename({{ symptom }} := Indicator)
  # pass dummy data to gtsummary to get summary table with p-value
  gtsummary::tbl_summary(
    data = df2,
    by = Treatment
  ) |>
    # use fisher's exact to be consistent across all symptoms
    gtsummary::add_p(
      test = gtsummary::everything() ~ 'fisher.test',
      pvalue_fun = gtsummary::label_style_pvalue(digits = 3)
    ) |>
    gtsummary::add_overall()
}


subj_model_tbl <- lapply(
  outcomes_subj,
  function(x) compare_subjects(ae_subj, x)
)

subj_tbl <- gtsummary::tbl_stack(
  tbls = subj_model_tbl
) |>
  gtsummary::add_q()

subj_tbl_df <- subj_tbl$table_body |>
  dplyr::select(
    variable, stat_0, stat_1, stat_2, p.value, q.value
  ) |>
  dplyr::rename(
    AE = variable,
    N_Overall = stat_0,
    N_Placebo = stat_1,
    N_Metformin = stat_2,
    subj_p = p.value,
    subj_fdr = q.value
  )

ae_table <- dplyr::left_join(
  x = ae_events_table,
  y = subj_tbl_df,
  by = "AE"
) |>
  dplyr::relocate(
    N_Overall, .before = `Events_Overall (PY = 36.92)`
  ) |>
  dplyr::relocate(
    N_Placebo, .before = `Events_Placebo (PY = 18.15)`
  ) |>
  dplyr::relocate(
    N_Metformin, .before = `Events_Metformin (PY = 18.77)`
  ) |>
  dplyr::mutate(
    dplyr::across(
      .cols = c(subj_p, subj_fdr),
      ~ dplyr::if_else(
        condition = !is.na(.x),
        true = .x |> round(3) |> format(nsmall = 3),
        false = NA
      )
    )
  )


openxlsx::write.xlsx(
  x = ae_table,
  file = "./analyses/MS_Tables/AE_Table_20250708.xlsx"
)
