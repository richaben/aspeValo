#' Mise en forme tableau protocole opération
#'
#' @param df_tab_protocole dataframe `tab_protocole` généré avec la fonction `mef_creer_table_fiches()`
#' @param code_ope numéro de l'opération pour filtre
#' @param tps_passage_peche dataframe `tps_passage_peche` généré avec la fonction `mef_creer_table_fiches()`
#'
#' @returns un tableau au format flextable
#' @export
#'
#' @importFrom dplyr filter pull select mutate across everything
#' @importFrom rlang .data
#' @importFrom stats setNames
#' @importFrom tibble tibble
#' @importFrom flextable flextable width align bold fontsize hline_top
#'
#' @examples
#' \dontrun{
#' tab_protocole_ope(
#'   code_ope = 4969,
#'   df_tab_protocole = tab_protocole,
#'   tps_passage_peche = tps_passage_peche)
#' }

tab_protocole_ope <-
  function(df_tab_protocole, code_ope, tps_passage_peche = NULL) {
    protocole <-
      df_tab_protocole |>
      dplyr::filter(.data$ope_id == code_ope) |>
      dplyr::pull(.data$pro_libelle) |>
      unique()

    temps_peche <-
      if (grepl("points", protocole)) {
        df_tab_protocole |>
          dplyr::filter(.data$ope_id == code_ope) |>
          dplyr::pull(.data$odp_duree_peche)
      } else {
        tps_passage_peche |>
          dplyr::filter(.data$ope_id == code_ope) |>
          dplyr::pull(.data$tps_total)
      }

    nb_pts_std <-
      if (grepl("points", protocole)) {
        df_tab_protocole |>
          dplyr::filter(.data$ope_id == code_ope) |>
          dplyr::select("tpe_libelle", "grp_nombre") |>
          unique() |>
          dplyr::filter(.data$tpe_libelle == "Points standards") |>
          dplyr::pull(.data$grp_nombre)
      } else {
        NA
      }

    nb_pts_comp <-
      if (grepl("points", protocole)) {
        pts_comp <-
          df_tab_protocole |>
          dplyr::filter(.data$ope_id == code_ope) |>
          dplyr::select("tpe_libelle", "grp_nombre") |>
          unique() |>
          dplyr::filter(.data$tpe_libelle == "Points compl\u00e9mentaires") |>
          dplyr::pull(.data$grp_nombre)

        if (length(pts_comp) == 0) {
          pts_comp <- NA
        }
        pts_comp
      } else {
        NA
      }

    tibble::tibble(
      objectifs = df_tab_protocole |>
        dplyr::filter(.data$ope_id == code_ope) |>
        dplyr::pull(.data$obj_libelle) |>
        unique() |>
        toString(),
      protocole_lib = df_tab_protocole |>
        dplyr::filter(.data$ope_id == code_ope) |>
        dplyr::pull(.data$pro_libelle) |>
        unique() |>
        toString(),
      temps_total = temps_peche,
      moyen_prosp = df_tab_protocole |>
        dplyr::filter(.data$ope_id == code_ope) |>
        dplyr::pull(.data$mop_libelle) |>
        unique(),
      nb_std = nb_pts_std,
      nb_comp = nb_pts_comp,
      commanditaire = df_tab_protocole |>
        dplyr::filter(.data$ope_id == code_ope) |>
        dplyr::pull(.data$commanditaire) |>
        unique(),
      operateur = df_tab_protocole |>
        dplyr::filter(.data$ope_id == code_ope) |>
        dplyr::pull(.data$operateur_peche) |>
        unique()
    ) |>
      unique() |>
      dplyr::mutate(
        commanditaire = gsub(
          x = .data$commanditaire,
          "OFFICE FRANCAIS DE LA BIODIVERSITE - ",
          replacement = ""
        ),
        operateur = gsub(
          x = .data$operateur,
          "OFFICE FRANCAIS DE LA BIODIVERSITE - ",
          replacement = ""
        )
      ) |>
      dplyr::mutate(
        dplyr::across(
          dplyr::everything(),
          ~ ifelse(is.na(.) | . == "NA", "-", .)
        )
      ) |>
      stats::setNames(c(
        "Objectifs de p\u00eache",
        "Protocole",
        "Temps total (min)",
        "Moyen de prospection",
        "Nombre de points standards",
        "Nombre de points compl\u00e9mentaires",
        "Commanditaire",
        "Op\u00e9rateur"
      )) |>
      flextable::flextable() |>
      flextable::width(width = 0.9) |>
      flextable::align(align = "left") |>
      flextable::bold(part = "header") |>
      flextable::fontsize(size = 7.5, part = "all") |>
      flextable::hline_top(part = "all")
  }
