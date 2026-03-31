#' Mise en forme tableau densité et biomasse des taxons capturés lors de l'opération
#'
#' @param df_tab_peuplement dataframe `tab_peuplement` généré avec la fonction `mef_creer_table_fiches()`
#' @param code_ope numéro de l'opération pour filtre
#'
#' @importFrom aspe mef_ajouter_surf_calc
#' @importFrom dplyr group_by filter summarise ungroup mutate
#' @importFrom rlang .data
#' @importFrom tidyr replace_na
#'
#' @returns un tableau résumé pour la densité et la biomasse des taxons capturés lors de l'opération
#' @export
#'
#' @examples
#' \dontrun{
#' tab_densite_biomasse_ope(tab_peuplement, code_ope = 91907)
#' }

tab_densite_biomasse_ope <- function(df_tab_peuplement, code_ope) {
  df_tab_peuplement |>
    dplyr::filter(.data$ope_id == code_ope) |>
    dplyr::group_by(
      .data$code_sta_pp,
      .data$sta_libelle_sandre,
      .data$ope_id,
      .data$esp_nom_commun,
      .data$esp_code_alternatif
    ) %>%
    dplyr::summarise(
      effectif = sum(.data$lop_effectif, na.rm = T),
      poids = sum(.data$lop_poids, na.rm = T),
      .groups = "drop_last"
    ) %>%
    dplyr::ungroup() %>%
    aspe::mef_ajouter_surf_calc() %>% # ajout de la surface prospectée
    dplyr::mutate(
      effectif = tidyr::replace_na(.data$effectif, 0),
      poids = tidyr::replace_na(.data$poids, 0)
    ) %>%
    droplevels() %>%
    dplyr::mutate(densite = 1000 * .data$effectif / .data$ope_surface_calculee) %>%
    dplyr::mutate(biomasse = 1000 * .data$poids / .data$ope_surface_calculee) %>%
    dplyr::mutate(
      perc_densite = paste0(
        sprintf("%4.1f", .data$densite / sum(.data$densite) * 100),
        "%"
      ),
      perc_biomasse = paste0(
        sprintf("%4.1f", .data$biomasse / sum(.data$biomasse) * 100),
        "%"
      )
    ) %>%
    dplyr::mutate(
      nom_taxons = paste0(.data$esp_nom_commun, ' (', .data$esp_code_alternatif, ')')
    )
}
