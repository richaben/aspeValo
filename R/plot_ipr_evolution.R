#' Graphique de l'évolution temporelle de l'IPR à la station
#'
#' Représente l'évolution de l'Indice Poisson Rivière (IPR) au fil des années
#' pour une station, avec un fond coloré indiquant les classes de qualité IPR.
#'
#' @param tab_ipr_station Un data frame contenant les valeurs IPR par année pour
#'   la station. Doit contenir les colonnes `annee` et `ipr`.
#' @param tab_param_ipr Un data frame des paramètres des classes IPR avec les
#'   colonnes `cli_borne_inf`, `cli_borne_sup` et `cli_libelle`. Typiquement
#'   issu de `df_test$col_ipr_classe`.
#'
#' @importFrom ggplot2 ggplot aes geom_rect scale_fill_manual scale_y_continuous
#'   scale_x_continuous geom_line geom_point theme_bw theme element_text
#'   element_line element_rect labs expansion
#' @importFrom rlang .data
#'
#' @returns Un objet ggplot2.
#' @export
#'
#' @examples
#' \dontrun{
#' tab_ipr_operation |>
#'   dplyr::filter(.data$code_sta_pp == "03178660_005") |>
#'   plot_ipr_evolution(tab_param_ipr = col_ipr_classe)
#' }
plot_ipr_evolution <- function(tab_ipr_station, tab_param_ipr) {
  col_ipr <- setNames(
    c("#1f78b4", "#b2df8a", "#ffff33", "#ff7f00", "#e41a1c"),
    c("Tr\u00e8s bon", 'Bon', 'Moyen', 'M\u00e9diocre', 'Mauvais')
  )

  tab_ipr_station %>%
    {
      ggplot(data = ., aes(group = 1)) +
        ggplot2::geom_rect(
          data = tab_param_ipr,
          ggplot2::aes(
            ymin = .data$cli_borne_inf,
            ymax = .data$cli_borne_sup,
            fill = .data$cli_libelle
          ),
          xmin = -Inf,
          xmax = Inf,
          alpha = 0.3
        ) +
        ggplot2::scale_fill_manual(values = col_ipr, name = 'Classes IPR') +
        ggplot2::scale_y_continuous(
          trans = "reverse",
          breaks = c(0, 5, 16, 25, 36, 60),
          limits = c(60, 0),
          expand = ggplot2::expansion(mult = c(0.05, 0.01))
        ) +
        ggplot2::scale_x_continuous(
          breaks = .$annee %>% unique() %>% sort(),
          limits = c(
            .$annee %>% unique() %>% min(),
            .$annee %>% unique() %>% max()
          )
        ) +

        ggplot2::geom_line(
          show.legend = F,
          lty = 2,
          ggplot2::aes(x = .data$annee, y = .data$ipr)
        ) +
        ggplot2::geom_point(
          size = 2.5,
          pch = 21,
          fill = "grey70",
          ggplot2::aes(x = .data$annee, y = .data$ipr)
        ) +

        ggplot2::theme_bw() +
        ggplot2::theme(
          plot.title = ggplot2::element_text(face = "bold", size = 8),
          legend.text = ggplot2::element_text(size = 8),
          strip.text = ggplot2::element_text(size = 8, face = "bold"),
          axis.title = ggplot2::element_text(size = 8, face = "bold"),
          axis.text.x = ggplot2::element_text(size = 8, angle = 45, hjust = 1),
          legend.title = ggplot2::element_text(size = 8, face = "bold"),
          panel.grid.major = ggplot2::element_line(colour = NA),
          panel.grid.minor = ggplot2::element_line(colour = NA),
          legend.position = "bottom",

          axis.text.y = ggplot2::element_text(size = 9),

          legend.box = "vertical",

          panel.background = ggplot2::element_rect(fill = NA),
          strip.text.x = ggplot2::element_text(size = 9, color = "white"),
          strip.background = ggplot2::element_rect(
            color = "black",
            fill = "grey30"
          )
        ) +
        ggplot2::labs(
          title = "Evolution de l'Indice Poisson Rivi\u00e8re (IPR)",
          x = NULL,
          y = 'Notes IPR'
        )
    }
}
