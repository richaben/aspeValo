tab_ipr_param_env <- function(df_tab_data_calcul_ipr, code_ope) {
  df_tab_data_calcul_ipr |>
    dplyr::filter(.data$ope_id == code_ope) |>
    dplyr::select(
      -"ope_id"
    ) |>
    dplyr::distinct() |>
    dplyr::mutate(
      dplyr::across(where(is.numeric) | where(is.factor), as.character)
    ) |>
    dplyr::mutate(
      dplyr::across(dplyr::everything(), ~ tidyr::replace_na(., "-"))
    ) |>
    flextable::flextable() %>%
    flextable::align(align = 'left') %>%
    flextable::bold(part = 'header') %>%
    flextable::width(width = 0.6) %>%
    flextable::fontsize(size = 7, part = c("all"))
}

# tab_ipr_param_env(
#   df_test$tab_data_calcul_ipr,
#   code_ope = 3998
# )
