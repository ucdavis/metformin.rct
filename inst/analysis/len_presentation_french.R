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

### French Only
fr_baseline <- met_baseline |>
  dplyr::filter(
    Language == "French",
    vas_tb2_lang > 0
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
fr_nar_vas <- baseline_corr(
  dataset =  fr_baseline,
  var1 = "nar_ndw50_a",
  var2 = "vas_tb2_lang",
  var1_label = "Baseline ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline VAS Language Abilities (cm)",
  var2_short_label = "VAS Language",
  covars = NULL, site_var = NULL,
  y_mult = 1.7,
  x_mult = 0.99
)
# Vineland Receptive and Expressive raw scores
fr_nar_vabs_recept <- baseline_corr(
  dataset =  fr_baseline,
  var1 = "nar_ndw50_a",
  var2 = "vabs3_rc_rs",
  var1_label = "Baseline ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline VABS Receptive Raw Score",
  var2_short_label = "Receptive",
  covars = NULL, site_var = NULL,
  y_mult =  1.75,
  x_mult = 1
)

fr_nar_vabs_express <- baseline_corr(
  dataset =  fr_baseline,
  var1 = "nar_ndw50_a",
  var2 = "vabs3_ec_rs",
  var1_label = "Baseline ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline VABS Expressive Raw Score",
  var2_short_label = "Expressive",
  covars = NULL, site_var = NULL,
  x_mult = 0.95,
  y_mult = 1.5,
  expand_mult = c(0.05, 0.05)
)
# ABC Inappropriate Speech
fr_nar_abc <- baseline_corr(
  dataset =  fr_baseline,
  var1 = "nar_ndw50_a",
  var2 = "ss_v_inapp_rev",
  var1_label = "Baseline ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline ABC Inappropriate Speech",
  var2_short_label = "Speech",
  covars = NULL, site_var = NULL,
  y_mult = 1.9,
  x_mult = 1
)

fr_nar_plot <- cowplot::plot_grid(
  fr_nar_abc$Plot, fr_nar_vas$Plot,
  fr_nar_vabs_recept$Plot, fr_nar_vabs_express$Plot,
  nrow = 2, ncol = 2,
  labels = "AUTO"
)
## ELS Conversation
# VAS - Language
fr_con_vas <- baseline_corr(
  dataset =  fr_baseline,
  var1 = "con_ndw50_a",
  var2 = "vas_tb2_lang",
  var1_label = "Baseline ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline VAS Language Abilities (cm)",
  var2_short_label = "VAS Language",
  covars = NULL, site_var = NULL,
  y_mult = 1.7,
  x_mult = 0.99
)
# Vineland Receptive and Expressive raw scores
fr_con_vabs_recept <- baseline_corr(
  dataset =  fr_baseline,
  var1 = "con_ndw50_a",
  var2 = "vabs3_rc_rs",
  var1_label = "Baseline ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline VABS Receptive Raw Score",
  var2_short_label = "Receptive",
  covars = NULL, site_var = NULL,
  y_mult =  1.6,
  x_mult = 0.97,
  expand_mult = c(0.05, 0.05)
)

fr_con_vabs_express <- baseline_corr(
  dataset =  fr_baseline,
  var1 = "con_ndw50_a",
  var2 = "vabs3_ec_rs",
  var1_label = "Baseline ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline VABS Expressive Raw Score",
  var2_short_label = "Expressive",
  covars =NULL, site_var = NULL,
  x_mult = 0.95,
  y_mult = 1.4,
  expand_mult = c(0.05, 0.05)
)
# ABC Inappropriate Speech
fr_con_abc <- baseline_corr(
  dataset =  fr_baseline,
  var1 = "con_ndw50_a",
  var2 = "ss_v_inapp_rev",
  var1_label = "Baseline ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Baseline ABC Inappropriate Speech",
  var2_short_label = "Speech",
  covars = NULL, site_var = NULL,
  y_mult = 1.9,
  x_mult = 1
)

fr_con_plot <- cowplot::plot_grid(
  fr_con_abc$Plot, fr_con_vas$Plot,
  fr_con_vabs_recept$Plot, fr_con_vabs_express$Plot,
  nrow = 2, ncol = 2,
  labels = "AUTO"
)

#### 2: Change Correlations ####
# Correlate change scores (baseline to end of treatment) for the same
# variables as above, again for the whole sample and then the various subgroups

### French
met_french <- met_analytic |> dplyr::filter(Language == "French")
## ELS Narrative
# VAS - Language
delta_fr_nar_vas <- delta_corr(
  dataset =  met_french,
  var1 = "nar_ndw50_a",
  var2 = "vas_tb2_lang",
  var1_label = "Change in ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Change in VAS Language Abilities (cm)",
  var2_short_label = "VAS Language",
  covars = NULL, site_var = NULL,
  y_mult = 5,
  x_mult = 1.05
)
# Vineland Receptive and Expressive raw scores
delta_fr_nar_vabs_recept <- delta_corr(
  dataset =  met_french,
  var1 = "nar_ndw50_a",
  var2 = "vabs3_rc_rs",
  var1_label = "Change in ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Change in VABS Receptive Raw Score",
  var2_short_label = "Receptive",
  covars = NULL, site_var = NULL,
  y_mult = 6
)

delta_fr_nar_vabs_express <- delta_corr(
  dataset =  met_french,
  var1 = "nar_ndw50_a",
  var2 = "vabs3_ec_rs",
  var1_label = "Change in ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Change in VABS Expressive Raw Score",
  var2_short_label = "Expressive",
  covars = NULL, site_var = NULL,
  y_mult = 5.5
)
# ABC Inappropriate Speech
delta_fr_nar_abc <- delta_corr(
  dataset =  met_french,
  var1 = "nar_ndw50_a",
  var2 = "ss_v_inapp_rev",
  var1_label = "Change in ELS Narrative\nNumber of Different Words in 50 c-units",
  var2_label = "Change in ABC Inappropriate Speech",
  var2_short_label = "Speech",
  covars = NULL, site_var = NULL,
  y_mult = 5,
  expand_mult = c(0.05, 0.075)
)

delta_fr_nar_plot <- cowplot::plot_grid(
  delta_fr_nar_abc$Plot, delta_fr_nar_vas$Plot,
  delta_fr_nar_vabs_recept$Plot, delta_fr_nar_vabs_express$Plot,
  nrow = 2, ncol = 2,
  labels = "AUTO"
)
## ELS Conversation
# VAS - Language
delta_fr_con_vas <- delta_corr(
  dataset =  met_french,
  var1 = "con_ndw50_a",
  var2 = "vas_tb2_lang",
  var1_label = "Change in ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Change in VAS Language Abilities (cm)",
  var2_short_label = "VAS Language",
  covars = NULL, site_var = NULL,
  y_mult = 4,
  x_mult = 1.05
)
# Vineland Receptive and Expressive raw scores
delta_fr_con_vabs_recept <- delta_corr(
  dataset =  met_french,
  var1 = "con_ndw50_a",
  var2 = "vabs3_rc_rs",
  var1_label = "Change in ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Change in VABS Receptive Raw Score",
  var2_short_label = "Receptive",
  covars = NULL, site_var = NULL,
  y_mult = 4
)

delta_fr_con_vabs_express <- delta_corr(
  dataset =  met_french,
  var1 = "con_ndw50_a",
  var2 = "vabs3_ec_rs",
  var1_label = "Change in ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Change in VABS Expressive Raw Score",
  var2_short_label = "Expressive",
  covars = NULL, site_var = NULL,
  y_mult = 4
)
# ABC Inappropriate Speech
delta_fr_con_abc <- delta_corr(
  dataset =  met_french,
  var1 = "con_ndw50_a",
  var2 = "ss_v_inapp_rev",
  var1_label = "Change in ELS Conversation\nNumber of Different Words in 50 c-units",
  var2_label = "Change in ABC Inappropriate Speech",
  var2_short_label = "Speech",
  covars = NULL, site_var = NULL,
  y_mult = 4,
  expand_mult = c(0.05, 0.075)
)

delta_fr_con_plot <- cowplot::plot_grid(
  delta_fr_con_abc$Plot, delta_fr_con_vas$Plot,
  delta_fr_con_vabs_recept$Plot, delta_fr_con_vabs_express$Plot,
  nrow = 2, ncol = 2,
  labels = "AUTO"
)


#### Export Baseline ####
# ### French
# ## Narrative
export_corr_figures(
  fig = fr_nar_abc$Plot,
  fig_name = "nar_abc_baseline.jpeg",
  type = "Baseline",
  strata = "French",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = fr_nar_vas$Plot,
  fig_name = "nar_vas_baseline.jpeg",
  type = "Baseline",
  strata = "French",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = fr_nar_vabs_recept$Plot,
  fig_name = "nar_vabs_recept_baseline.jpeg",
  type = "Baseline",
  strata = "French",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = fr_nar_vabs_express$Plot,
  fig_name = "nar_vabs_express_baseline.jpeg",
  type = "Baseline",
  strata = "French",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
## Conversation
export_corr_figures(
  fig = fr_con_abc$Plot,
  fig_name = "con_abc_baseline.jpeg",
  type = "Baseline",
  strata = "French",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = fr_con_vas$Plot,
  fig_name = "con_vas_baseline.jpeg",
  type = "Baseline",
  strata = "French",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = fr_con_vabs_recept$Plot,
  fig_name = "con_vabs_recept_baseline.jpeg",
  type = "Baseline",
  strata = "French",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = fr_con_vabs_express$Plot,
  fig_name = "con_vabs_express_baseline.jpeg",
  type = "Baseline",
  strata = "French",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)

#### Export Delta ####
# ### French
# ## Narrative
export_corr_figures(
  fig = delta_fr_nar_abc$Plot,
  fig_name = "nar_abc_delta.jpeg",
  type = "Delta",
  strata = "French",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = delta_fr_nar_vas$Plot,
  fig_name = "nar_vas_delta.jpeg",
  type = "Delta",
  strata = "French",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = delta_fr_nar_vabs_recept$Plot,
  fig_name = "nar_vabs_recept_delta.jpeg",
  type = "Delta",
  strata = "French",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = delta_fr_nar_vabs_express$Plot,
  fig_name = "nar_vabs_express_delta.jpeg",
  type = "Delta",
  strata = "French",
  els_var = "Narrative",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
## Conversation
export_corr_figures(
  fig = delta_fr_con_abc$Plot,
  fig_name = "con_abc_delta.jpeg",
  type = "Delta",
  strata = "French",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = delta_fr_con_vas$Plot,
  fig_name = "con_vas_delta.jpeg",
  type = "Delta",
  strata = "French",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = delta_fr_con_vabs_recept$Plot,
  fig_name = "con_vabs_recept_delta.jpeg",
  type = "Delta",
  strata = "French",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
export_corr_figures(
  fig = delta_fr_con_vabs_express$Plot,
  fig_name = "con_vabs_express_delta.jpeg",
  type = "Delta",
  strata = "French",
  els_var = "Conversation",
  device = "jpeg",
  width = 5, height = 5, dpi = 600
)
