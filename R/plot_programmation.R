#' Graphique de la programmation des opérations par réseau et opérateur
#'
#' @description Trace un graphique montrant les opérations de pêche réalisées
#'   sur une station, en faisant apparaître le réseau de suivi (couleur) et
#'   l'opérateur de pêche (forme du point). Un bandeau grisé met en évidence
#'   la dernière année disponible dans les données.
#'
#' @param tab_info_sta dataframe issu de `mef_creer_table_fiches()`.
#'   Doit contenir les colonnes `code_sta_pp`, `sta_libelle_sandre`, `ope_id`,
#'   `annee`, `ope_date`, `obj_libelle`, `operateur_peche`.
#'
#' @importFrom dplyr filter select mutate
#' @importFrom tidyr pivot_longer
#' @importFrom stringr str_detect str_extract
#' @importFrom ggplot2 ggplot aes geom_point geom_rect scale_shape_manual scale_fill_manual
#'   scale_x_discrete labs xlab ylab theme theme_bw element_text guides guide_legend
#' @importFrom ggtext element_textbox_simple
#' @importFrom rlang .data
#' @importFrom glue glue
#'
#' @returns un objet `ggplot`
#' @export
#'
#' @examples
#' \dontrun{
#' tab_info_sta |>
#'   dplyr::filter(code_sta_pp == "03178660_005") |>
#'   plot_programmation()
#' }

plot_programmation <- function(tab_info_sta) {
  # Palettes fixes réseau et opérateur ----------------------------------------
  # col_reseau <- c(
  #   "RCS" = "#4daf4a",
  #   "RHP" = "#8073ac",
  #   "RRP" = "#ff7f00"
  # )
  nom_reseau <-
    stringr::str_wrap(
      c(
        "RCS \u2013 R\u00e9seau de Contr\u00f4le de Surveillance",
        "RHP \u2013 R\u00e9seau Hydrobiologique Piscicole",
        "RRP \u2013 R\u00e9seau de R\u00e9f\u00e9rence P\u00e9renne"
      ),
      width = 10
    )

  col_reseau <- setNames(
    c("#4daf4a", "#8073ac", "#ff7f00"),
    nom_reseau
  )

  # triangle plein = Régie OFB, cercle plein = Prestataire
  shape_operateur <- c(
    "R\u00e9gie" = 24,
    "Prestataire" = 21
  )

  # Mise en forme des données --------------------------------------------------
  df_plot <-
    tab_info_sta |>
    dplyr::select(
      "code_sta_pp",
      "sta_libelle_sandre",
      "ope_id",
      "annee",
      "obj_libelle",
      "operateur_peche"
    ) |>
    dplyr::mutate(
      # Régie OFB vs Prestataire
      operateur_peche = ifelse(
        stringr::str_detect(
          .data$operateur_peche,
          "OFFICE FRANCAIS DE LA BIODIVERSITE"
        ),
        "R\u00e9gie",
        "Prestataire"
      ),
      # Extraire les 3 premières lettres majuscules = code réseau (RCS, RHP, RRP)
      #obj_libelle = stringr::str_extract(.data$obj_libelle, "^[A-Z]{3}")
      obj_libelle = stringr::str_wrap(.data$obj_libelle, width = 10)
    ) |>
    unique() |>
    tidyr::pivot_longer(
      cols = "obj_libelle",
      names_to = "variable",
      values_to = "Reseau"
    )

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
      y = .data$Reseau,
      shape = .data$operateur_peche,
      fill = .data$Reseau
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
    ggplot2::geom_point(colour = "black", size = 4) +
    ggplot2::scale_fill_manual(
      name = "R\u00e9seau",
      values = col_reseau
    ) +
    ggplot2::scale_shape_manual(
      name = "Op\u00e9rateur",
      values = shape_operateur
    ) +
    ggplot2::scale_x_discrete() +
    ggplot2::guides(
      fill = "none",
      shape = ggplot2::guide_legend(
        override.aes = list(fill = NA, size = 5)
      )
    ) +
    ggplot2::xlab("Ann\u00e9es") +
    ggplot2::ylab(NULL) +
    ggplot2::labs(
      title = "Programmation et R\u00e9seaux de suivi"
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      axis.text.y = ggplot2::element_text(face = "bold", size = 7),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
      plot.title = ggplot2::element_text(face = "bold", size = 9),
      plot.subtitle = ggtext::element_textbox_simple(size = 9),
      legend.title = ggplot2::element_text(face = "bold"),
      legend.position = "bottom"
    )
}
