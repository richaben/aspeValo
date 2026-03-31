#' Graphique des classes de tailles des captures d'une station
#'
#' @description Trace un graphique en violon des tailles individuelles mesurées
#'   lors d'une opération de pêche, par espèce capturée. Pour chaque taxon, la
#'   distribution des tailles de l'opération est représentée (violon + points
#'   individuels), avec indication de la médiane de l'opération et de la médiane
#'   historique (toutes années antérieures confondues). Un panneau de légende
#'   explicatif est ajouté en bas du graphique.
#'
#' @param tab_peuplement_historique Dataframe contenant les données de
#'   peuplement historiques. Doit contenir au minimum les colonnes
#'   `code_sta_pp`, `sta_libelle_sandre`, `annee`, `esp_code_alternatif`,
#'   `esp_nom_commun` et `mei_taille`.
#' @param code_station_pp Chaîne de caractères. Code de la station point de
#'   prélèvement (ex. `"03178660_005"`).
#' @param annee_sel Entier. Année de l'opération à mettre en valeur. Les années
#'   strictement inférieures constituent la référence historique.
#'
#' @importFrom dplyr filter pull group_by summarise ungroup select left_join
#'   mutate
#' @importFrom forcats fct_rev
#' @importFrom ggplot2 ggplot aes geom_violin geom_jitter geom_point
#'   coord_flip labs theme_bw theme element_text position_jitter
#' @importFrom ggrepel geom_text_repel
#' @importFrom ggtext element_textbox_simple
#' @importFrom glue glue
#' @importFrom grDevices gray
#' @importFrom patchwork wrap_plots plot_layout
#' @importFrom stats median
#'
#' @returns Un objet `patchwork` composé du graphique principal (violons par
#'   espèce) et d'un panneau de légende explicatif généré par
#'   `violin_plot_legend()`.
#' @export
#'
#' @examples
#' \dontrun{
#' plot_tailles_captures(
#'   tab_peuplement_historique,
#'   code_station_pp = "03178660_005",
#'   annee_sel = 2019
#' )
#' }
plot_tailles_captures <-
  function(tab_peuplement_historique, code_station_pp, annee_sel) {
    code_station_pp <- code_station_pp
    stat_libelle_nom <- unique(tab_peuplement_historique$sta_libelle_sandre)

    title_plot <-
      glue::glue(
        "Classes de tailles pour les individus captur\u00e9s
        Station n°{code_station_pp} - {stat_libelle_nom})"
      )

    list_sp_annee <- tab_peuplement_historique |>
      dplyr::filter(.data$code_sta_pp == code_station_pp) |>
      dplyr::filter(.data$annee == annee_sel) |>
      dplyr::pull(esp_code_alternatif) |>
      unique()

    df_tab_taille_historique <-
      tab_peuplement_historique |>
      dplyr::filter(.data$code_sta_pp == code_station_pp) |>
      dplyr::filter(.data$annee < annee_sel) |>
      dplyr::filter(.data$esp_code_alternatif %in% list_sp_annee) |>
      dplyr::group_by(esp_code_alternatif, esp_nom_commun) %>%
      dplyr::summarise(
        taille_max_historiq = max(mei_taille, na.rm = TRUE),
        taille_min_historiq = min(mei_taille, na.rm = TRUE),
        taille_moy_historiq = mean(mei_taille, na.rm = TRUE),
        taille_med_historiq = median(mei_taille, na.rm = TRUE),
        .groups = 'drop_last'
      ) %>%
      dplyr::ungroup() %>%
      dplyr::select(esp_code_alternatif, starts_with("taille_"))

    df_tab_taille_operation <-
      tab_peuplement_historique |>
      dplyr::filter(.data$code_sta_pp == code_station_pp) |>
      dplyr::filter(.data$annee == annee_sel) |>
      group_by(esp_code_alternatif, esp_nom_commun) %>%
      summarise(
        taille_med = median(mei_taille, na.rm = T),
        taille_moy = mean(mei_taille, na.rm = T),
        taille_min = min(mei_taille, na.rm = T),
        taille_max = max(mei_taille, na.rm = T),
        nb_ind = n(),
        .groups = 'drop_last'
      ) |>
      left_join(df_tab_taille_historique, by = c("esp_code_alternatif")) |>
      mutate(code_sta_pp = code_station_pp, .before = 1)

    tab_taille_ind_operation <- tab_peuplement_historique |>
      dplyr::filter(.data$code_sta_pp == code_station_pp) |>
      dplyr::filter(.data$annee == annee_sel) |>
      dplyr::select(code_sta_pp, esp_code_alternatif, mei_taille)

    plot_tailles_captures <-
      ggplot2::ggplot(
        data = tab_taille_ind_operation,
        ggplot2::aes(
          x = forcats::fct_rev(esp_code_alternatif),
          y = mei_taille,
          group = esp_code_alternatif,
          fill = esp_code_alternatif
        )
      ) +
      ggplot2::geom_violin(
        alpha = 0.4,
        width = 1,
        show.legend = F,
        col = gray(0.5, 0.4)
      ) +
      ggplot2::geom_jitter(
        data = tab_taille_ind_operation,
        ggplot2::aes(
          y = mei_taille,
          x = forcats::fct_rev(esp_code_alternatif),
          fill = esp_code_alternatif
        ),
        position = ggplot2::position_jitter(width = 0.2, height = 0, seed = 22),
        show.legend = F,
        pch = 21,
        size = 1.8,
        alpha = 0.9,
        col = 'white'
      ) +
      ggrepel::geom_text_repel(
        data = df_tab_taille_operation,
        ggplot2::aes(
          x = forcats::fct_rev(esp_code_alternatif), #col = `Taxon - Code alternatif`,
          y = taille_med,
          label = paste0(taille_med, ' mm')
        ),
        show.legend = F,
        fontface = 'bold.italic',
        size = 2.5,
        alpha = 0.95,
        #fill="white",
        segment.color = 'black',
        #nudge_x = 0.25,
        segment.curvature = 0.1,
        segment.angle = 20,
        force = 1,
        #box.padding = 0.15,
        #label.padding = 0.45,
        seed = 22,
        #direction = 'both',
        min.segment.length = 0.2
      ) +
      ggplot2::geom_point(
        data = df_tab_taille_operation,
        ggplot2::aes(
          x = forcats::fct_rev(esp_code_alternatif),
          y = taille_med_historiq
        ),
        show.legend = F,
        size = 1.5,
        pch = 8,
        col = 'black',
        stroke = 0.5
      ) +
      ggplot2::geom_point(
        data = df_tab_taille_operation,
        ggplot2::aes(
          x = forcats::fct_rev(esp_code_alternatif),
          y = taille_med
        ),
        show.legend = F,
        size = 2.5,
        pch = 23,
        col = 'black',
        stroke = 0.8
      ) +
      ggplot2::coord_flip() +
      ggplot2::labs(
        title = title_plot,
        x = "Taxons",
        y = "Taille des individus (mm)",
        caption = glue::glue(
          "Source: ASPE (OFB, eaufrance.fr)\n \u00a9OFB",
          format(Sys.time(), '%Y'),
          "- Date d\'\u00e9dition:",
          format(Sys.time(), '%d/%m/%Y')
        )
      ) +
      ggplot2::theme_bw() +
      ggplot2::theme(
        title = ggtext::element_textbox_simple(size = 7),
        axis.text = ggplot2::element_text(size = 7),
        plot.title = ggplot2::element_text(face = "bold"),
        axis.text.x = element_text(angle = 0, hjust = 0.5)
      )

    layout <- "
AAAA
BB##
"
    patchwork::wrap_plots(
      plot_tailles_captures,
      violin_plot_legend()
    ) +
      patchwork::plot_layout(design = layout, heights = c(4, 1.5))
  }

# plot_tailles_captures(
#   tab_peuplement_historique,
#   code_station_pp = "03178660_005",
#   annee_sel = 2019
# )
