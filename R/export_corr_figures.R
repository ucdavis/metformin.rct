#' @title Figure Export Helper
#' @export

export_corr_figures <- function(fig, fig_name, type, strata, els_var, ...) {
  if (!(type %in% c('Baseline', 'Delta'))) {
    stop("type must be 'Baseline' or 'Delta'")
  }

  if (!(strata %in% c('All', 'English', 'French', 'Age6', 'Age12'))) {
    stop("strata must be one of the following: 'All', 'English', 'French', 'Age6', 'Age12'")
  }

  if (!(els_var %in% c('Narrative', 'Conversation'))) {
    stop("els_var must be one of the following: 'Narrative', 'Conversation'")
  }

  output_folder <- glue::glue("analyses/Len/{type}/{strata}/{els_var}") |>
    fs::dir_create()

  file_destination <- glue::glue(
    "{output_folder}/{fig_name}"
  )

  ggplot2::ggsave(
    plot = fig,
    filename = file_destination,
    ...
  )
}
