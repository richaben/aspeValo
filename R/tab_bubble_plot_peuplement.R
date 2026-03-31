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

# tab_bubble_plot_peuplement(
#   df_test$tab_peuplement,
#   code_station = "03178660_005"
# )
