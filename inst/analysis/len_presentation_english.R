#### Request for Len's Presentation ####
# devtools::load_all()
met_analytic <- metformin.rct::met_analytic |>
  dplyr::mutate(
    Site = Site |> factor() |> relevel(ref = "UCD")
  )

met_baseline <- met_analytic |>
  dplyr::filter(redcap_event_name == "Baseline Visit (Visit 1)")
#### 1a: Baseline Correlations ####
# At baseline, correlations between the two lexical diversity measures used
# as our primary outcomes and  (a) Visual Analog Scale question on language
# impairments,( b) Vineland receptive raw score and expressive raw score,
# and (c) ABC inappropriate speech score. Do this for the whole sample and
# then separately for English vs. French speakers and then separately
# for 6- to 11-year-olds vs. the remaining participants

#### 1b: Baseline Correlation Plots ####
# b.	Draw regression plots showing pairwise correlations and individual data
# plots. In plots, please include slope (beta) and p-value for the association
# and R2 value. Don’t include the whole regression equation. Only the main beta
# and its respected p-value.

eng_baseline <- met_baseline |>
  dplyr::filter(
    Language == "English"
  ) |>
  dplyr::mutate(
    dplyr::across(
      .cols = c("demo_age", "leit3_nv_iq"),
      ~ .x - mean(.x, na.rm = TRUE),
      .names = "{col}_center"
    )
  )

## ELS Narrative
# VAS - Language
eng_nar_vas <- baseline_corr(
  dataset =  eng_baseline,
  var1 = "nar_ndw50_a",
  var2 = "vas_tb2_lang",
  var1_label = "Baseline ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline VAS Language Abilities (cm)",
  var2_short_label = "VAS Language",
  covars = c("sex", "demo_age_center", "leit3_nv_iq_center"),
  y_mult = 1.6,
  x_mult = 0.001
)
# Vineland Receptive and Expressive raw scores
eng_nar_vabs_recept <- baseline_corr(
  dataset =  eng_baseline,
  var1 = "nar_ndw50_a",
  var2 = "vabs3_rc_rs",
  var1_label = "Baseline ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline VABS Receptive Raw Score",
  var2_short_label = "Receptive",
  covars = c("sex", "demo_age_center", "leit3_nv_iq_center"),
  y_mult =  1.6,
  x_mult = 1.3
)

eng_nar_vabs_express <- baseline_corr(
  dataset =  eng_baseline,
  var1 = "nar_ndw50_a",
  var2 = "vabs3_ec_rs",
  var1_label = "Baseline ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline VABS Expressive Raw Score",
  var2_short_label = "Expressive",
  covars = c("sex", "demo_age_center", "leit3_nv_iq_center"),
  x_mult = 1.6,
  y_mult = 1.3,
  expand_mult = c(0.02, 0.05)
)
# ABC Inappropriate Speech
eng_nar_abc <- baseline_corr(
  dataset =  eng_baseline,
  var1 = "nar_ndw50_a",
  var2 = "ss_v_inapp_rev",
  var1_label = "Baseline ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline ABC Inappropriate Speech",
  var2_short_label = "Speech",
  covars = c("sex", "demo_age_center", "leit3_nv_iq_center"),
  y_mult = 1.7,
  x_mult = 1
)

eng_nar_plot <- cowplot::plot_grid(
  eng_nar_abc$Plot, eng_nar_vas$Plot,
  eng_nar_vabs_recept$Plot, eng_nar_vabs_express$Plot,
  nrow = 2, ncol = 2,
  labels = "AUTO"
)
## ELS Conversation
# VAS - Language
eng_con_vas <- baseline_corr(
  dataset =  eng_baseline,
  var1 = "con_ndw50_a",
  var2 = "vas_tb2_lang",
  var1_label = "Baseline ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline VAS Language Abilities (cm)",
  var2_short_label = "VAS Language",
  covars = c("sex", "demo_age_center", "leit3_nv_iq_center"),
  y_mult = 1.6,
  x_mult = 0.001
)
# Vineland Receptive and Expressive raw scores
eng_con_vabs_recept <- baseline_corr(
  dataset =  eng_baseline,
  var1 = "con_ndw50_a",
  var2 = "vabs3_rc_rs",
  var1_label = "Baseline ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline VABS Receptive Raw Score",
  var2_short_label = "Receptive",
  covars = c("sex", "demo_age_center", "leit3_nv_iq_center"),
  y_mult =  1.6,
  x_mult = 1.3
)

eng_con_vabs_express <- baseline_corr(
  dataset =  eng_baseline,
  var1 = "con_ndw50_a",
  var2 = "vabs3_ec_rs",
  var1_label = "Baseline ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline VABS Expressive Raw Score",
  var2_short_label = "Expressive",
  covars = c("sex", "demo_age_center", "leit3_nv_iq_center"),
  x_mult = 1.6,
  y_mult = 1.3,
  expand_mult = c(0.02, 0.05)
)
# ABC Inappropriate Speech
eng_con_abc <- baseline_corr(
  dataset =  eng_baseline,
  var1 = "con_ndw50_a",
  var2 = "ss_v_inapp_rev",
  var1_label = "Baseline ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline ABC Inappropriate Speech",
  var2_short_label = "Speech",
  covars = c("sex", "demo_age_center", "leit3_nv_iq_center"),
  y_mult = 1.75,
  x_mult = 1
)

eng_con_plot <- cowplot::plot_grid(
  eng_con_abc$Plot, eng_con_vas$Plot,
  eng_con_vabs_recept$Plot, eng_con_vabs_express$Plot,
  nrow = 2, ncol = 2,
  labels = "AUTO"
)

#### 2: Change Correlations ####
# Correlate change scores (baseline to end of treatment) for the same
# variables as above, again for the whole sample and then the various subgroups
### English
met_english <- met_analytic |> dplyr::filter(Language == "English")
## ELS Narrative
# VAS - Language
delta_eng_nar_vas <- delta_corr(
  dataset =  met_english,
  var1 = "nar_ndw50_a",
  var2 = "vas_tb2_lang",
  var1_label = "Change in ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Change in VAS Language Abilities (cm)",
  var2_short_label = "VAS Language",
  covars = c("sex", "demo_age", "leit3_nv_iq"),
  y_mult = 4,
  x_mult = 1.2
)
# Vineland Receptive and Expressive raw scores
delta_eng_nar_vabs_recept <- delta_corr(
  dataset =  met_english,
  var1 = "nar_ndw50_a",
  var2 = "vabs3_rc_rs",
  var1_label = "Change in ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Change in VABS Receptive Raw Score",
  var2_short_label = "Receptive",
  covars = c("sex", "demo_age", "leit3_nv_iq"),
  y_mult = 4
)

delta_eng_nar_vabs_express <- delta_corr(
  dataset =  met_english,
  var1 = "nar_ndw50_a",
  var2 = "vabs3_ec_rs",
  var1_label = "Change in ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Change in VABS Expressive Raw Score",
  var2_short_label = "Expressive",
  covars = c("sex", "demo_age", "leit3_nv_iq"),
  y_mult = 4
)
# ABC Inappropriate Speech
delta_eng_nar_abc <- delta_corr(
  dataset =  met_english,
  var1 = "nar_ndw50_a",
  var2 = "ss_v_inapp_rev",
  var1_label = "Change in ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Change in ABC Inappropriate Speech",
  var2_short_label = "Speech",
  covars = c("sex", "demo_age", "leit3_nv_iq"),
  y_mult = 4,
  expand_mult = c(0.05, 0.075)
)

delta_eng_nar_plot <- cowplot::plot_grid(
  delta_eng_nar_abc$Plot, delta_eng_nar_vas$Plot,
  delta_eng_nar_vabs_recept$Plot, delta_eng_nar_vabs_express$Plot,
  nrow = 2, ncol = 2,
  labels = "AUTO"
)
## ELS Conversation
# VAS - Language
delta_eng_con_vas <- delta_corr(
  dataset =  met_english,
  var1 = "con_ndw50_a",
  var2 = "vas_tb2_lang",
  var1_label = "Change in ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Change in VAS Language Abilities (cm)",
  var2_short_label = "VAS Language",
  covars = c("sex", "demo_age", "leit3_nv_iq"),
  y_mult = 4,
  x_mult = 1.2
)
# Vineland Receptive and Expressive raw scores
delta_eng_con_vabs_recept <- delta_corr(
  dataset =  met_english,
  var1 = "con_ndw50_a",
  var2 = "vabs3_rc_rs",
  var1_label = "Change in ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Change in VABS Receptive Raw Score",
  var2_short_label = "Receptive",
  covars = c("sex", "demo_age", "leit3_nv_iq"),
  y_mult = 4
)

delta_eng_con_vabs_express <- delta_corr(
  dataset =  met_english,
  var1 = "con_ndw50_a",
  var2 = "vabs3_ec_rs",
  var1_label = "Change in ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Change in VABS Expressive Raw Score",
  var2_short_label = "Expressive",
  covars = c("sex", "demo_age", "leit3_nv_iq"),
  y_mult = 4
)
# ABC Inappropriate Speech
delta_eng_con_abc <- delta_corr(
  dataset =  met_english,
  var1 = "con_ndw50_a",
  var2 = "ss_v_inapp_rev",
  var1_label = "Change in ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Change in ABC Inappropriate Speech",
  var2_short_label = "Speech",
  covars = c("sex", "demo_age", "leit3_nv_iq"),
  y_mult = 4,
  expand_mult = c(0.05, 0.075)
)

delta_eng_con_plot <- cowplot::plot_grid(
  delta_eng_con_abc$Plot, delta_eng_con_vas$Plot,
  delta_eng_con_vabs_recept$Plot, delta_eng_con_vabs_express$Plot,
  nrow = 2, ncol = 2,
  labels = "AUTO"
)

#### Export Baseline ####
# ### English
# ## Narrative
export_corr_figures(
  fig = eng_nar_abc$Plot,
  fig_name = "nar_abc_baseline.jpeg",
  type = "Baseline",
  strata = "English",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = eng_nar_vas$Plot,
  fig_name = "nar_vas_baseline.jpeg",
  type = "Baseline",
  strata = "English",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = eng_nar_vabs_recept$Plot,
  fig_name = "nar_vabs_recept_baseline.jpeg",
  type = "Baseline",
  strata = "English",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = eng_nar_vabs_express$Plot,
  fig_name = "nar_vabs_express_baseline.jpeg",
  type = "Baseline",
  strata = "English",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
## Conversation
export_corr_figures(
  fig = eng_con_abc$Plot,
  fig_name = "con_abc_baseline.jpeg",
  type = "Baseline",
  strata = "English",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = eng_con_vas$Plot,
  fig_name = "con_vas_baseline.jpeg",
  type = "Baseline",
  strata = "English",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = eng_con_vabs_recept$Plot,
  fig_name = "con_vabs_recept_baseline.jpeg",
  type = "Baseline",
  strata = "English",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = eng_con_vabs_express$Plot,
  fig_name = "con_vabs_express_baseline.jpeg",
  type = "Baseline",
  strata = "English",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)

#### Export Delta ####
# ### English
# ## Narrative
export_corr_figures(
  fig = delta_eng_nar_abc$Plot,
  fig_name = "nar_abc_delta.jpeg",
  type = "Delta",
  strata = "English",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = delta_eng_nar_vas$Plot,
  fig_name = "nar_vas_delta.jpeg",
  type = "Delta",
  strata = "English",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = delta_eng_nar_vabs_recept$Plot,
  fig_name = "nar_vabs_recept_delta.jpeg",
  type = "Delta",
  strata = "English",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = delta_eng_nar_vabs_express$Plot,
  fig_name = "nar_vabs_express_delta.jpeg",
  type = "Delta",
  strata = "English",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
## Conversation
export_corr_figures(
  fig = delta_eng_con_abc$Plot,
  fig_name = "con_abc_delta.jpeg",
  type = "Delta",
  strata = "English",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = delta_eng_con_vas$Plot,
  fig_name = "con_vas_delta.jpeg",
  type = "Delta",
  strata = "English",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = delta_eng_con_vabs_recept$Plot,
  fig_name = "con_vabs_recept_delta.jpeg",
  type = "Delta",
  strata = "English",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = delta_eng_con_vabs_express$Plot,
  fig_name = "con_vabs_express_delta.jpeg",
  type = "Delta",
  strata = "English",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
