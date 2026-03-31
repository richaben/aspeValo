#' Plot de la densité et de la biomasse des taxons capturés lors de l'opération
#'
#' @param df_densite_biomasse_ope le tableau de données issu de la fonction `tab_densite_biomasse_ope()`
#'
#' @importFrom dplyr mutate if_else
#' @importFrom forcats fct_reorder
#' @importFrom ggplot2 ggplot aes geom_col xlab ylab scale_fill_discrete theme_bw geom_text scale_color_manual ggtitle theme element_text
#' @importFrom rlang .data
#' @importFrom ggtext element_textbox_simple
#' @importFrom glue glue
#' @importFrom patchwork wrap_plots plot_annotation
#'
#' @returns un graphique avec la densité et la biomasse des taxons capturés lors de l'opération
#' @export
#'
#' @examples
#' \dontrun{
#' tab_densite_biomasse_ope(df_test$tab_peuplement, code_ope = 91907) |>
#' plot_densite_biomasse_ope()
#' }

plot_densite_biomasse_ope <- function(df_densite_biomasse_ope) {
  titre <- glue::glue(
    'Station n\u00b0{unique(df_densite_biomasse_ope$code_sta_pp)} - {unique(df_densite_biomasse_ope$sta_libelle_sandre)} '
  )

  graph_densite <-
    df_densite_biomasse_ope %>%
    dplyr::mutate(
      place = dplyr::if_else(.data$perc_densite > 12, 1.2, -0.1)
    ) %>%
    ggplot2::ggplot(
      ggplot2::aes(
        y = forcats::fct_reorder(.data$esp_code_alternatif, .data$effectif),
        x = .data$densite
      )
    ) +
    ggplot2::geom_col(fill = "#2166ACFF") +
    ggplot2::xlab("Densit\u00e9 (nombre d\'individus au 1000m\u00b2)") +
    ggplot2::ylab("Taxons") +
    ggplot2::scale_fill_discrete(guide = "none") +
    ggplot2::theme_bw() +
    ggplot2::geom_text(
      ggplot2::aes(
        label = .data$perc_densite,
        hjust = .data$place,
        col = factor(.data$place)
      ),
      size = 2.5,
      fontface = "bold",
      show.legend = F
    ) +
    ggplot2::scale_color_manual(values = c("black", "white")) +
    ggplot2::ggtitle(
      ggtext::element_textbox_simple(
        "Densit\u00e9s - nombre d\'individus pour 1000m\u00b2"
      )
    ) +
    ggplot2::theme(
      title = ggplot2::element_text(size = 7),
      axis.text = ggplot2::element_text(size = 7),
      plot.title = ggplot2::element_text(face = "bold")
    )

  graph_biomasse <-
    df_densite_biomasse_ope %>%
    dplyr::mutate(
      place = dplyr::if_else(.data$perc_biomasse > 12, 1.2, -0.1)
    ) %>%
    ggplot2::ggplot(
      ggplot2::aes(
        y = forcats::fct_reorder(.data$esp_code_alternatif, .data$effectif),
        x = .data$biomasse
      )
    ) +
    ggplot2::geom_col(fill = "darkgreen") +
    ggplot2::xlab("Biomasse (g) pour 1000m\u00b2") +
    ggplot2::ylab("Taxons") +
    ggplot2::scale_fill_discrete(guide = "none") +
    ggplot2::theme_bw() +
    ggplot2::geom_text(
      ggplot2::aes(
        label = .data$perc_biomasse,
        hjust = .data$place,
        col = factor(.data$place)
      ),
      size = 2.5,
      fontface = "bold",
      show.legend = F
    ) +
    ggplot2::scale_color_manual(values = c("black", "white")) +
    ggplot2::ggtitle(
      ggtext::element_textbox_simple(
        'Biomasse - poids (g) des individus captur\u00e9s pour 1000m\u00b2'
      )
    ) +
    ggplot2::theme(
      title = ggplot2::element_text(size = 7),
      axis.text = ggplot2::element_text(size = 7),
      plot.title = ggplot2::element_text(face = "bold")
    )
  patchwork::wrap_plots(graph_densite, graph_biomasse, ncol = 2) +
    patchwork::plot_annotation(
      title = ggtext::element_textbox_simple(titre),
      caption = paste(
        "Source: ASPE (OFB, eaufrance.fr)\n \u00a9OFB",
        format(Sys.time(), '%Y'),
        "- Date d\'\u00e9dition:",
        format(Sys.time(), '%d/%m/%Y')
      ),
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(size = 10, face = "bold"),
        plot.subtitle = ggplot2::element_text(size = 8)
      )
    )
}
