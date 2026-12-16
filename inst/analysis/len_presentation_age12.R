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

### Ages 12+
age12_baseline <- met_baseline |>
  dplyr::filter(demo_age >= 12) |>
  dplyr::mutate(
    dplyr::across(
      .cols = c("demo_age", "leit3_nv_iq"),
      ~ .x - mean(.x, na.rm = TRUE),
      .names = "{col}_center"
    )
  )

## ELS Narrative
# VAS - Language
age12_nar_vas <- baseline_corr(
  dataset =  age12_baseline,
  var1 = "nar_ndw50_a",
  var2 = "vas_tb2_lang",
  var1_label = "Baseline ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline VAS Language Abilities (cm)",
  var2_short_label = "VAS Language",
  covars = c("sex", "demo_age_center", "leit3_nv_iq_center"),
  y_mult = 1.5,
  x_mult = 0.001
)
# Vineland Receptive and Expressive raw scores
age12_nar_vabs_recept <- baseline_corr(
  dataset =  age12_baseline,
  var1 = "nar_ndw50_a",
  var2 = "vabs3_rc_rs",
  var1_label = "Baseline ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline VABS Receptive Raw Score",
  var2_short_label = "Receptive",
  covars = c("sex", "demo_age_center", "leit3_nv_iq_center"),
  y_mult =  1.6,
  x_mult = 0.8
)

age12_nar_vabs_express <- baseline_corr(
  dataset =  age12_baseline,
  var1 = "nar_ndw50_a",
  var2 = "vabs3_ec_rs",
  var1_label = "Baseline ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline VABS Expressive Raw Score",
  var2_short_label = "Expressive",
  covars = c("sex", "demo_age_center", "leit3_nv_iq_center"),
  x_mult = 0.75,
  expand_mult = c(0.02, 0.05)
)
# ABC Inappropriate Speech
age12_nar_abc <- baseline_corr(
  dataset =  age12_baseline,
  var1 = "nar_ndw50_a",
  var2 = "ss_v_inapp_rev",
  var1_label = "Baseline ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline ABC Inappropriate Speech",
  var2_short_label = "Speech",
  covars = c("sex", "demo_age_center", "leit3_nv_iq_center"),
  y_mult = 1.7,
  x_mult = 1
)

age12_nar_plot <- cowplot::plot_grid(
  age12_nar_abc$Plot, age12_nar_vas$Plot,
  age12_nar_vabs_recept$Plot, age12_nar_vabs_express$Plot,
  nrow = 4, ncol = 1
)
## ELS Conversation
# VAS - Language
age12_con_vas <- baseline_corr(
  dataset =  age12_baseline,
  var1 = "con_ndw50_a",
  var2 = "vas_tb2_lang",
  var1_label = "Baseline ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline VAS Language Abilities (cm)",
  var2_short_label = "VAS Language",
  covars = c("sex", "demo_age_center", "leit3_nv_iq_center"),
  y_mult = 1.5,
  x_mult = 0.001
)
# Vineland Receptive and Expressive raw scores
age12_con_vabs_recept <- baseline_corr(
  dataset =  age12_baseline,
  var1 = "con_ndw50_a",
  var2 = "vabs3_rc_rs",
  var1_label = "Baseline ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline VABS Receptive Raw Score",
  var2_short_label = "Receptive",
  covars = c("sex", "demo_age_center", "leit3_nv_iq_center"),
  y_mult = 1.5,
  x_mult = 0.8
)

age12_con_vabs_express <- baseline_corr(
  dataset =  age12_baseline,
  var1 = "con_ndw50_a",
  var2 = "vabs3_ec_rs",
  var1_label = "Baseline ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline VABS Expressive Raw Score",
  var2_short_label = "Expressive",
  covars = c("sex", "demo_age_center", "leit3_nv_iq_center"),
  expand_mult = c(0.02, 0.05),
  x_mult = 0.75
)
# ABC Inappropriate Speech
age12_con_abc <- baseline_corr(
  dataset =  age12_baseline,
  var1 = "con_ndw50_a",
  var2 = "ss_v_inapp_rev",
  var1_label = "Baseline ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline ABC Inappropriate Speech",
  var2_short_label = "Speech",
  covars = c("sex", "demo_age_center", "leit3_nv_iq_center"),
  y_mult = 1.7,
  x_mult = 1
)

age12_con_plot <- cowplot::plot_grid(
  age12_con_abc$Plot, age12_con_vas$Plot,
  age12_con_vabs_recept$Plot, age12_con_vabs_express$Plot,
  nrow = 4, ncol = 1
)

#### 2: Change Correlations ####
# Correlate change scores (baseline to end of treatment) for the same
# variables as above, again for the whole sample and then the various subgroups
### Ages 12+
met_age12 <- met_analytic |> dplyr::filter(demo_age >= 12)
## ELS Narrative
# VAS - Language
delta_age12_nar_vas <- delta_corr(
  dataset =  met_age12,
  var1 = "nar_ndw50_a",
  var2 = "vas_tb2_lang",
  var1_label = "Change in ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Change in VAS Language Abilities (cm)",
  var2_short_label = "VAS Language",
  covars = c("sex", "demo_age", "leit3_nv_iq"),
  y_mult = 3,
  x_mult = 1.5
)
# Vineland Receptive and Expressive raw scores
delta_age12_nar_vabs_recept <- delta_corr(
  dataset =  met_age12,
  var1 = "nar_ndw50_a",
  var2 = "vabs3_rc_rs",
  var1_label = "Change in ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Change in VABS Receptive Raw Score",
  var2_short_label = "Receptive",
  covars = c("sex", "demo_age", "leit3_nv_iq"),
  y_mult = 3
)

delta_age12_nar_vabs_express <- delta_corr(
  dataset =  met_age12,
  var1 = "nar_ndw50_a",
  var2 = "vabs3_ec_rs",
  var1_label = "Change in ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Change in VABS Expressive Raw Score",
  var2_short_label = "Expressive",
  covars = c("sex", "demo_age", "leit3_nv_iq"),
  y_mult = 3
)
# ABC Inappropriate Speech
delta_age12_nar_abc <- delta_corr(
  dataset =  met_age12,
  var1 = "nar_ndw50_a",
  var2 = "ss_v_inapp_rev",
  var1_label = "Change in ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Change in ABC Inappropriate Speech",
  var2_short_label = "Speech",
  covars = c("sex", "demo_age", "leit3_nv_iq"),
  y_mult = 3,
  expand_mult = c(0.05, 0.075)
)

delta_age12_nar_plot <- cowplot::plot_grid(
  delta_age12_nar_abc$Plot, delta_age12_nar_vas$Plot,
  delta_age12_nar_vabs_recept$Plot, delta_age12_nar_vabs_express$Plot,
  nrow = 2, ncol = 2,
  labels = "AUTO"
)
## ELS Conversation
# VAS - Language
delta_age12_con_vas <- delta_corr(
  dataset =  met_age12,
  var1 = "con_ndw50_a",
  var2 = "vas_tb2_lang",
  var1_label = "Change in ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Change in VAS Language Abilities (cm)",
  var2_short_label = "VAS Language",
  covars = c("sex", "demo_age", "leit3_nv_iq"),
  y_mult = 3,
  x_mult = 1.5
)
# Vineland Receptive and Expressive raw scores
delta_age12_con_vabs_recept <- delta_corr(
  dataset =  met_age12,
  var1 = "con_ndw50_a",
  var2 = "vabs3_rc_rs",
  var1_label = "Change in ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Change in VABS Receptive Raw Score",
  var2_short_label = "Receptive",
  covars = c("sex", "demo_age", "leit3_nv_iq"),
  y_mult = 3
)

delta_age12_con_vabs_express <- delta_corr(
  dataset =  met_age12,
  var1 = "con_ndw50_a",
  var2 = "vabs3_ec_rs",
  var1_label = "Change in ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Change in VABS Expressive Raw Score",
  var2_short_label = "Expressive",
  covars = c("sex", "demo_age", "leit3_nv_iq"),
  y_mult = 3
)
# ABC Inappropriate Speech
delta_age12_con_abc <- delta_corr(
  dataset =  met_age12,
  var1 = "con_ndw50_a",
  var2 = "ss_v_inapp_rev",
  var1_label = "Change in ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Change in ABC Inappropriate Speech",
  var2_short_label = "Speech",
  covars = c("sex", "demo_age", "leit3_nv_iq"),
  y_mult = 3
)

delta_age12_con_plot <- cowplot::plot_grid(
  delta_age12_con_abc$Plot, delta_age12_con_vas$Plot,
  delta_age12_con_vabs_recept$Plot, delta_age12_con_vabs_express$Plot,
  nrow = 2, ncol = 2,
  labels = "AUTO"
)

#### Export Baseline ####
### Age 12+
## Narrative
export_corr_figures(
  fig = age12_nar_abc$Plot,
  fig_name = "nar_abc_baseline.jpeg",
  type = "Baseline",
  strata = "Age12",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = age12_nar_vas$Plot,
  fig_name = "nar_vas_baseline.jpeg",
  type = "Baseline",
  strata = "Age12",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = age12_nar_vabs_recept$Plot,
  fig_name = "nar_vabs_recept_baseline.jpeg",
  type = "Baseline",
  strata = "Age12",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = age12_nar_vabs_express$Plot,
  fig_name = "nar_vabs_express_baseline.jpeg",
  type = "Baseline",
  strata = "Age12",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
## Conversation
export_corr_figures(
  fig = age12_con_abc$Plot,
  fig_name = "con_abc_baseline.jpeg",
  type = "Baseline",
  strata = "Age12",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = age12_con_vas$Plot,
  fig_name = "con_vas_baseline.jpeg",
  type = "Baseline",
  strata = "Age12",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = age12_con_vabs_recept$Plot,
  fig_name = "con_vabs_recept_baseline.jpeg",
  type = "Baseline",
  strata = "Age12",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = age12_con_vabs_express$Plot,
  fig_name = "con_vabs_express_baseline.jpeg",
  type = "Baseline",
  strata = "Age12",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)

#### Export Delta ####
### Age 12+
## Narrative
export_corr_figures(
  fig = delta_age12_nar_abc$Plot,
  fig_name = "nar_abc_delta.jpeg",
  type = "Delta",
  strata = "Age12",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = delta_age12_nar_vas$Plot,
  fig_name = "nar_vas_delta.jpeg",
  type = "Delta",
  strata = "Age12",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = delta_age12_nar_vabs_recept$Plot,
  fig_name = "nar_vabs_recept_delta.jpeg",
  type = "Delta",
  strata = "Age12",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = delta_age12_nar_vabs_express$Plot,
  fig_name = "nar_vabs_express_delta.jpeg",
  type = "Delta",
  strata = "Age12",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
## Conversation
export_corr_figures(
  fig = delta_age12_con_abc$Plot,
  fig_name = "con_abc_delta.jpeg",
  type = "Delta",
  strata = "Age12",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = delta_age12_con_vas$Plot,
  fig_name = "con_vas_delta.jpeg",
  type = "Delta",
  strata = "Age12",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = delta_age12_con_vabs_recept$Plot,
  fig_name = "con_vabs_recept_delta.jpeg",
  type = "Delta",
  strata = "Age12",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = delta_age12_con_vabs_express$Plot,
  fig_name = "con_vabs_express_delta.jpeg",
  type = "Delta",
  strata = "Age12",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
