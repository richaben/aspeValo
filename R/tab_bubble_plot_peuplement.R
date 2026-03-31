#' Mise en forme des données du peuplement pour le bubble plot
#'
#' @description Prépare un data frame agrégé par espèce et par année à partir
#'   du tableau de peuplement, pour alimenter la fonction [plot_peuplement()].
#'   Les espèces participant au calcul de l'IPR (présentes dans la donnée
#'   package `esp_contrib_ipr`) sont identifiées pour un affichage en gras
#'   dans le graphique.
#'
#' @param tab_peuplement Un data frame issu du pipeline ASPE contenant les
#'   captures par lot d'opération. Doit contenir les colonnes `code_sta_pp`,
#'   `sta_libelle_sandre`, `annee`, `esp_code_alternatif`, `esp_nom_commun`
#'   et `lop_effectif`.
#' @param code_station Identifiant(s) de station(s) à sélectionner (chaîne
#'   de caractères, accepte plusieurs valeurs).
#'
#' @importFrom dplyr filter select mutate group_by summarise ungroup case_when
#' @importFrom glue glue
#' @importFrom rlang .data
#'
#' @returns Un data frame agrégé à la maille espèce × année × station, avec
#'   une colonne `font_esp_ipr` indiquant le style typographique de chaque
#'   espèce (`"bold.italic"` pour les espèces IPR, `"plain"` sinon).
#' @export
#'
#' @examples
#' \dontrun{
#' tab_bubble_plot_peuplement(
#'   df_test$tab_peuplement,
#'   code_station = "03178660_005"
#' )
#' }
tab_bubble_plot_peuplement <- function(tab_peuplement, code_station) {
  df_plot <-
    tab_peuplement |>
    dplyr::filter(code_sta_pp %in% code_station) %>%
    dplyr::select(
      sta_libelle_sandre,
      code_sta_pp,
      annee,
      esp_code_alternatif,
      esp_nom_commun,
      lop_effectif
    ) %>%
    dplyr::mutate(
      nom_label = glue::glue("{sta_libelle_sandre} ({code_sta_pp})")
    ) %>%
    dplyr::group_by(
      code_sta_pp,
      nom_label,
      annee,
      esp_code_alternatif,
      esp_nom_commun
    ) %>%
    dplyr::summarise(n_effectif = sum(lop_effectif), .groups = "drop_last") %>%
    dplyr::ungroup() %>%
    dplyr::filter(n_effectif > 0) %>%
    dplyr::mutate(
      font_esp_ipr = dplyr::case_when(
        esp_code_alternatif %in% esp_contrib_ipr$Code ~ 'bold.italic',
        TRUE ~ 'plain'
      )
    )
  df_plot
}
