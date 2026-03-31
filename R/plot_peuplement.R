#' Graphique du peuplement piscicole d'une station
#'
#' @description Trace un graphique de type "bubble plot" représentant la
#'   composition du peuplement piscicole au fil des années, accompagné d'un
#'   graphique de richesse spécifique. Les espèces participant au calcul de
#'   l'IPR sont affichées en gras sur l'axe des ordonnées. Un bandeau grisé
#'   met en évidence la dernière année disponible dans les données.
#'
#' @param tab_bubble_plot_peuplement dataframe issu de
#'   `tab_bubble_plot_peuplement()`. Doit contenir les colonnes
#'   `esp_code_alternatif`, `font_esp_ipr`, `annee`, `n_effectif`,
#'   `nom_label`, `code_sta_pp`, `esp_nom_commun`.
#'
#' @importFrom dplyr select group_by summarise arrange mutate if_else
#' @importFrom forcats fct_rev
#' @importFrom stringr str_wrap
#' @importFrom ggplot2 ggplot aes geom_rect geom_point geom_line
#'   scale_x_continuous scale_y_continuous scale_y_discrete scale_size
#'   facet_wrap theme_bw theme element_text element_rect element_blank
#'   xlab ylab unit expansion
#' @importFrom ggtext element_markdown
#' @importFrom patchwork plot_layout
#'
#' @returns Un objet `ggplot` composé de deux panneaux assemblés avec
#'   `patchwork` : le bubble plot du peuplement (haut) et la richesse
#'   spécifique par année (bas).
#' @export
#'
#' @examples
#' \dontrun{
#' tab_bubble_plot_peuplement(
#'   df_test$tab_peuplement,
#'   code_station = "03178660_005"
#' ) |>
#'   plot_peuplement()
#' }
plot_peuplement <- function(tab_bubble_plot_peuplement) {
  font_esp_ipr <-
    tab_bubble_plot_peuplement %>%
    dplyr::select("esp_code_alternatif", "font_esp_ipr") %>%
    unique() %>%
    dplyr::arrange(.data$esp_code_alternatif)

  # Labels avec balises HTML <b> pour les espèces IPR (ggtext::element_markdown)
  labels_esp <- font_esp_ipr %>%
    dplyr::mutate(
      label_html = dplyr::if_else(
        .data$font_esp_ipr == "bold",
        paste0("<b>", .data$esp_code_alternatif, "</b>"),
        .data$esp_code_alternatif
      )
    )
  labels_vec <- stats::setNames(
    labels_esp$label_html,
    labels_esp$esp_code_alternatif
  )

  bubble_part_a <-
    tab_bubble_plot_peuplement %>%
    ggplot2::ggplot() +
    ggplot2::aes(
      x = .data$annee,
      y = forcats::fct_rev(.data$esp_code_alternatif)
    ) +
    ggplot2::geom_rect(
      xmin = (tab_bubble_plot_peuplement$annee %>% max() - 0.5),
      xmax = (tab_bubble_plot_peuplement$annee %>% max() + 0.5),
      ymax = Inf,
      ymin = -Inf,
      fill = "grey90",
      alpha = 0.1
    ) +
    # size scoped dans geom_point uniquement (évite l'héritage par geom_rect)
    ggplot2::geom_point(
      ggplot2::aes(size = .data$n_effectif),
      alpha = 0.9,
      fill = "#1B9E77",
      pch = 21
    ) +
    ggplot2::scale_x_continuous(
      breaks = tab_bubble_plot_peuplement$annee %>% unique() %>% sort(),
      limits = c(
        tab_bubble_plot_peuplement$annee %>% unique() %>% min(),
        tab_bubble_plot_peuplement$annee %>% unique() %>% max()
      )
    ) +
    xlab("Ann\u00e9es") +
    ylab("Taxons") +
    ggplot2::scale_y_discrete(labels = labels_vec) +
    ggplot2::scale_size(
      name = "Effectifs",
      range = c(0.5, 8),
      breaks = c(1, 10, 50, 100, 250, 500, 1000),
      limits = c(
        tab_bubble_plot_peuplement$n_effectif %>% min(),
        tab_bubble_plot_peuplement$n_effectif %>% max()
      )
    ) +
    ggplot2::facet_wrap(ggplot2::vars(stringr::str_wrap(.data$nom_label, 30))) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      # element_markdown() interprète les balises HTML des labels
      axis.text.y = ggtext::element_markdown(),
      strip.text.x = ggplot2::element_text(
        size = 7,
        color = "white",
        face = 'bold'
      ),
      strip.background = ggplot2::element_rect(
        color = "black",
        fill = "grey30"
      ),
      legend.position = 'right',
      legend.text = ggplot2::element_text(size = 8),
      legend.title = ggplot2::element_text(size = 8)
    )

  bubble_part_b <-
    tab_bubble_plot_peuplement %>%
    dplyr::group_by(.data$annee, .data$code_sta_pp, .data$nom_label) %>%
    dplyr::summarise(
      Richesse = length(.data$esp_nom_commun),
      .groups = "drop_last"
    ) %>%
    ggplot2::ggplot() +
    ggplot2::aes(x = .data$annee, y = .data$Richesse) +
    ggplot2::geom_rect(
      xmin = (tab_bubble_plot_peuplement$annee %>% max() - 0.5),
      xmax = (tab_bubble_plot_peuplement$annee %>% max() + 0.5),
      ymax = Inf,
      ymin = -Inf,
      fill = "grey90",
      alpha = 0.1
    ) +
    ggplot2::geom_line(lty = 2, linewidth = 0.5) +
    ggplot2::geom_point(pch = 23, size = 2, fill = 'grey80') +
    ggplot2::scale_y_continuous(
      breaks = integer_breaks(n = 4),
      expand = ggplot2::expansion(mult = c(0.1, 0.2))
    ) +
    ggplot2::scale_x_continuous(
      breaks = tab_bubble_plot_peuplement$annee %>% unique() %>% sort(),
      limits = c(
        tab_bubble_plot_peuplement$annee %>% unique() %>% min(),
        tab_bubble_plot_peuplement$annee %>% unique() %>% max()
      )
    ) +
    ggplot2::xlab("Ann\u00e9es") +
    ggplot2::theme_bw() +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      strip.text.x = ggplot2::element_text(size = 7, color = "white"),
      strip.background = ggplot2::element_rect(
        color = "black",
        fill = "grey30"
      ),
      legend.position = 'right',
      legend.text = ggplot2::element_text(size = 8),
      legend.title = ggplot2::element_text(size = 8),
      axis.text.x = ggplot2::element_text(size = 8, angle = 45, hjust = 1)
    )

  plot_bubble_assemblage <-
    (bubble_part_a +
      ggplot2::theme(
        plot.margin = ggplot2::unit(c(0.0, 0.3, 0.0, 0.15), "cm"),
        axis.text.x = ggplot2::element_blank(),
        axis.title.x = ggplot2::element_blank()
      )) /
    bubble_part_b +
    patchwork::plot_layout(heights = c(5, 0.8)) +
    ggplot2::labs(
      caption = paste(
        "Source: ASPE (OFB, eaufrance.fr)\n \u00a9OFB",
        format(Sys.time(), '%Y'),
        "- Date d\'\u00e9dition:",
        format(Sys.time(), '%d/%m/%Y')
      )
    )

  plot_bubble_assemblage
}

# df_test$tab_peuplement |>
#   dplyr::filter(.data$annee <= 2025) |>
#   tab_bubble_plot_peuplement(
#     code_station = "03178660_005"
#   ) |>
#   plot_peuplement()
