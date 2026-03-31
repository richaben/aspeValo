#' Tableau des paramètres environnementaux utilisés pour le calcul de l'IPR
#'
#' @description Met en forme sous forme de tableau flextable les paramètres
#'   environnementaux associés au calcul de l'IPR pour une opération donnée.
#'   Les valeurs manquantes sont remplacées par `"-"`.
#'
#' @param df_tab_data_calcul_ipr Un data frame contenant les données de calcul
#'   IPR par opération. Doit contenir la colonne `ope_id`.
#' @param code_ope Identifiant numérique de l'opération de pêche à représenter.
#'
#' @importFrom dplyr filter select distinct mutate across where everything
#' @importFrom tidyr replace_na
#' @importFrom flextable flextable align bold width fontsize
#' @importFrom rlang .data
#'
#' @returns Un objet `flextable`.
#' @export
#'
#' @examples
#' \dontrun{
#' tab_ipr_param_env(df_test$tab_data_calcul_ipr, code_ope = 3998)
#' }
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
