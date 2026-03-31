#' Panneau de légende pour le graphique des tailles de captures
#'
#' @description Génère un graphique explicatif destiné à servir de légende pour
#'   `plot_tailles_captures()`. Il illustre, à partir de données fictives, la
#'   signification des différents éléments graphiques : distribution historique
#'   (violon), individus capturés lors de l'opération (points), médiane de
#'   l'opération (losange) et médiane historique (astérisque).
#'
#' @returns Un objet `ggplot`.
#'
#' @importFrom dplyr group_by summarise slice
#' @importFrom ggplot2 ggplot aes geom_violin geom_point position_jitter
#'   theme_bw theme element_text element_blank labs arrow
#' @importFrom ggrepel geom_text_repel
#' @importFrom grDevices gray
#' @importFrom stats median rnorm
#' @importFrom stringr str_wrap
#' @importFrom tidyr pivot_longer
#'
#' @keywords internal
violin_plot_legend <- function() {
  # Fake data legend
  set.seed(22)
  sample_df <- data.frame(
    Taxon = "XXX",
    Taille = rnorm(n = 300, sd = 50, mean = 250)
  )
  sample_df$Taille[50:150] <- 400:500
  sample_df <- sample_df %>% rbind(data.frame(Taxon = "XXX", Taille = 550))
  sample_df_stat <-
    sample_df %>%
    dplyr::group_by(Taxon) %>%
    dplyr::summarise(
      `Médiane historique` = median(Taille),
      `Minimum historique` = min(Taille),
      `Maximum historique` = max(Taille),
      .groups = 'drop_last'
    )

  sample_ope <- data.frame(
    Taxon = "XXX",
    Taille = rnorm(n = 100, sd = 80, mean = 310)
  ) %>%
    dplyr::slice(1:60)

  pos <- ggplot2::position_jitter(seed = 1, width = 0.1, height = 0.15)

  sample_df %>%
    ggplot2::ggplot() +
    ggplot2::aes(x = Taille, y = Taxon) +
    ggplot2::geom_violin(
      fill = '#99d8c9',
      alpha = 0.4,
      width = 0.5,
      show.legend = F,
      col = gray(0.5, 0.4)
    ) +
    ggplot2::geom_point(
      data = sample_ope,
      ggplot2::aes(y = Taxon, x = Taille),
      position = pos,
      show.legend = F,
      pch = 21,
      size = 2,
      alpha = 0.8,
      fill = '#41ae76',
      #col=gray(0.1,0.8),
      col = 'white'
    ) +

    # mediane operation
    ggplot2::geom_point(
      data = sample_ope,
      ggplot2::aes(y = Taxon, x = median(Taille)),
      show.legend = F,
      size = 3,
      pch = 23,
      col = 'black',
      stroke = 1,
      fill = '#41ae76',
      alpha = 0.4
    ) +

    # legende individus historique
    ggplot2::geom_point(
      data = sample_ope[1, ],
      ggplot2::aes(y = Taxon, x = 150),
      show.legend = F,
      pch = 21,
      size = 2,
      alpha = 0.8,
      fill = '#41ae76',
      #col=gray(0.1,0.8),
      col = 'white'
    ) +

    ggrepel::geom_text_repel(
      data = sample_ope[1, ],
      ggplot2::aes(y = Taxon, x = 150),
      label = stringr::str_wrap("Individu captur\u00e9 lors de l\'op\u00e9ration", 20),
      seed = 1,
      fontface = 'italic',
      min.segment.length = 0,
      nudge_y = -0.25,
      point.padding = 0.55,
      force_pull = 1,
      size = 2,
      arrow = ggplot2::arrow(length = grid::unit(0.25, 'cm'), type = 'closed')
    ) +
    # mediane historique
    ggplot2::geom_point(
      data = sample_df_stat,
      ggplot2::aes(y = Taxon, x = `Médiane historique`),
      show.legend = F,
      size = 3,
      pch = 8,
      col = 'black',
      stroke = 0.5
    ) +

    ggrepel::geom_text_repel(
      data = sample_ope %>%
        dplyr::group_by(Taxon) %>%
        dplyr::summarise(mediane = median(Taille)),
      ggplot2::aes(x = mediane),
      label = stringr::str_wrap("M\u00e9diane de l\'op\u00e9ration", 15),
      seed = 1,
      fontface = 'italic',
      min.segment.length = 0,
      nudge_y = -0.40,
      nudge_x = -20,
      point.padding = 1,
      force_pull = 1,
      size = 2,
      arrow = ggplot2::arrow(length = grid::unit(0.25, 'cm'), type = 'closed')
    ) +

    ggrepel::geom_text_repel(
      data = sample_ope[1, ],
      ggplot2::aes(y = Taxon, x = 450),
      col = "#238b45",
      size = 2,
      fontface = 'italic',
      nudge_x = 0.15,
      label = stringr::str_wrap("Distribution historique", 20)
    ) +

    # legend
    ggrepel::geom_text_repel(
      data = sample_df_stat %>% tidyr::pivot_longer(-Taxon),
      ggplot2::aes(x = value, label = stringr::str_wrap(name, 15)),
      min.segment.length = 0,
      nudge_y = 0.35,
      force_pull = 1,
      size = 2,
      point.padding = 0.55,
      arrow = ggplot2::arrow(length = grid::unit(0.25, 'cm'), type = 'closed')
    ) +
    # theme
    ggplot2::theme_bw() +
    ggplot2::theme(
      axis.text = ggplot2::element_text(size = 7),
      axis.title = ggplot2::element_text(size = 7),
      #axis.text.x = element_blank(),
      axis.text.y = ggplot2::element_blank(),
      #axis.ticks = element_blank(),
      panel.grid = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(angle = 0, hjust = 0.5, size = 7),
      aspect.ratio = 1 / 2,
      #axis.title = element_blank(),
      plot.title = ggplot2::element_text(hjust = 0, size = 7)
    ) +
    ggplot2::labs(title = "L\u00e9gende explicative")
}

violin_plot_legend()
