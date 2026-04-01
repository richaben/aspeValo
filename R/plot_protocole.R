#' Graphique des protocoles de pêche réalisés par station
#'
#' @description Trace un graphique montrant les protocoles de pêche réalisés
#'   sur une station au fil des années (protocole et mode de prospection en
#'   couleur). Un bandeau grisé met en évidence la dernière année disponible
#'   dans les données.
#'
#' @param tab_protocole dataframe issu de `mef_creer_table_fiches()`.
#'   Doit contenir les colonnes `code_sta_pp`, `sta_libelle_sandre`, `ope_id`,
#'   `annee`, `obj_libelle`, `pro_libelle`, `mop_libelle`.
#'
#' @importFrom dplyr select distinct mutate
#' @importFrom ggplot2 ggplot aes geom_point geom_rect scale_x_discrete
#'   xlab ylab labs theme theme_bw element_text element_blank guides guide_legend
#' @importFrom ggtext element_textbox_simple
#' @importFrom rlang .data
#'
#' @returns un objet `ggplot`
#' @export
#'
#' @examples
#' \dontrun{
#' tab_protocole |>
#'   dplyr::filter(code_sta_pp == "03178660_005") |>
#'   plot_protocole()
#' }

plot_protocole <- function(tab_protocole) {
  # Mise en forme des données --------------------------------------------------
  df_plot <-
    tab_protocole |>
    dplyr::select(
      "code_sta_pp",
      "sta_libelle_sandre",
      "ope_id",
      "annee",
      "obj_libelle",
      "pro_libelle",
      "mop_libelle"
    ) |>
    dplyr::distinct() |>
    dplyr::mutate(
      Protocole = paste(.data$pro_libelle, .data$mop_libelle, sep = " - ")
    ) |>
    dplyr::select("code_sta_pp", "annee", "Protocole")

  # Bandeau sur la dernière année disponible dans les données ------------------
  # Avec un axe discret, les niveaux sont mappés à des entiers 1, 2, 3...
  n_annees <- length(unique(df_plot$annee))
  xmin_sel <- n_annees - 0.5
  xmax_sel <- n_annees + 0.5

  # Graphique ------------------------------------------------------------------
  ggplot2::ggplot(
    df_plot,
    ggplot2::aes(
      x = factor(.data$annee),
      y = .data$code_sta_pp,
      fill = .data$Protocole
    )
  ) +
    ggplot2::geom_rect(
      xmin = xmin_sel,
      xmax = xmax_sel,
      ymin = -Inf,
      ymax = Inf,
      fill = "grey90",
      alpha = 0.1,
      inherit.aes = FALSE
    ) +
    ggplot2::geom_point(size = 4, pch = 23) +
    ggplot2::scale_x_discrete() +
    ggplot2::xlab("Ann\u00e9es") +
    ggplot2::ylab(NULL) +
    ggplot2::labs(
      title = "Protocole(s) r\u00e9alis\u00e9(s)"
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      axis.text.y = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
      plot.title = ggplot2::element_text(face = "bold", size = 9),
      plot.subtitle = ggtext::element_textbox_simple(size = 9),
      legend.title = ggplot2::element_text(face = "bold"),
      legend.position = "bottom"
    ) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2, byrow = TRUE))
}
