#' Graphique de la probabilité de présence des taxons pour une opération
#'
#' Affiche sous forme de barres horizontales la probabilité de présence de chaque
#' taxon pour une opération donnée. Les taxons sont colorés selon leur statut
#' de présence observée (présent ou absent).
#'
#' @param tab_ipr_proba Un data frame contenant les probabilités de présence par
#'   taxon et par opération. Doit contenir les colonnes `ope_id`, `annee`,
#'   `esp_code_alternatif2`, `ppi_valeur_probabilite` et `presence`.
#' @param code_ope Identifiant numérique de l'opération de pêche à représenter.
#'
#' @importFrom dplyr filter mutate arrange
#' @importFrom forcats fct_reorder
#' @importFrom ggplot2 ggplot aes geom_bar coord_flip labs scale_y_continuous
#'   theme_bw theme element_blank element_text element_rect scale_fill_manual
#' @importFrom ggtext element_markdown
#' @importFrom glue glue
#' @importFrom scales percent
#' @importFrom rlang .data
#'
#' @returns Un objet ggplot2.
#' @export
#'
#' @examples
#' \dontrun{
#' plot_ipr_proba(tab_ipr_proba, code_ope = 3998)
#' }
plot_ipr_proba <- function(tab_ipr_proba, code_ope) {
  df_plot <-
    tab_ipr_proba |>
    dplyr::filter(.data$ope_id == code_ope) |>
    dplyr::mutate(
      esp_code_alternatif2 = forcats::fct_reorder(
        .data$esp_code_alternatif2,
        .data$ppi_valeur_probabilite
      ),
      couleur = ifelse(
        .data$presence == "Pr\u00e9sence",
        "#009392FF",
        "#CF597EFF"
      ),
      esp_label = glue::glue(
        "<span style=\'color:{couleur}\'>{esp_code_alternatif2}</span>"
      ),
      esp_label = forcats::fct_reorder(
        .data$esp_label,
        .data$ppi_valeur_probabilite
      )
    ) |>
    dplyr::arrange(.data$esp_code_alternatif2)

  annee_selection_ope <- unique(df_plot$annee)

  couleur_proba <- setNames(unique(df_plot$couleur), unique(df_plot$presence))

  title_plot <- glue::glue(
    "Pr\u00e9sence / absence des taxons en {annee_selection_ope} (op\u00e9ration {code_ope}),\net leur probabilit\u00e9 de pr\u00e9sence associ\u00e9e"
  )

  ggplot2::ggplot(
    data = df_plot,
    ggplot2::aes(
      x = .data$esp_label,
      y = .data$ppi_valeur_probabilite,
      fill = .data$presence
    )
  ) +
    ggplot2::geom_bar(
      stat = "identity",
      col = "grey10",
      linewidth = 0.1,
      width = 0.8
    ) +
    ggplot2::coord_flip() +
    ggplot2::labs(
      x = NULL,
      y = "Probabilit\u00e9 de pr\u00e9sence",
      title = ggtext::element_textbox_simple(title_plot),
      fill = NULL
    ) +
    ggplot2::scale_y_continuous(labels = scales::percent) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor.y = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(size = 7.5),
      axis.text.y = ggtext::element_markdown(size = 7.5),
      legend.text = ggplot2::element_text(size = 8),
      plot.title = ggplot2::element_text(face = "bold", size = 8),
      legend.position = c(0.85, 0.15),
      legend.box.background = ggplot2::element_rect(
        color = "grey50",
        linewidth = 0.1
      )
    ) +
    ggplot2::scale_fill_manual(values = couleur_proba)
}

# plot_ipr_proba(df_test$tab_ipr_proba, code_ope = 3998)
