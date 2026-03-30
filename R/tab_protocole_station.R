#' Mise en forme tableau protocole operation
#'
#' @param df_tab dataframe `tab_protocole` généré avec la fonction `mef_creer_table_fiches()`
#' @param code_ope numéro de l'opération pour filtre
#'
#' @returns un tableau au format flextable
#' @export
#'
#' @examples
#'
tab_protocole_station <-
  function(df_tab, code_ope) {
    # type protocole
    protocole <-
      df_tab |>
      dplyr::filter(ope_id == code_ope) |>
      dplyr::pull(pro_libelle) |>
      unique()

    # pour temps peche

    temps_peche <-
      if (grepl("points", protocole)) {
        df_tab |>
          dplyr::filter(ope_id == code_ope) |>
          dplyr::pull(odp_duree_peche)
      } else {
        tps_passage_peche |>
          dplyr::filter(ope_id == code_ope) |>
          dplyr::pull(tps_total)
      }

    # pour nb de points
    nb_pts_std <-
      if (grepl("points", protocole)) {
        df_tab |>
          dplyr::filter(ope_id == code_ope) |>
          dplyr::select(tpe_libelle, grp_nombre) |>
          unique() |>
          dplyr::filter(tpe_libelle == 'Points standards') |>
          dplyr::pull(grp_nombre)
      } else {
        NA
      }

    nb_pts_comp <-
      if (grepl("points", protocole)) {
        pts_comp <-
          df_tab |>
          dplyr::filter(ope_id == code_ope) |>
          dplyr::select(tpe_libelle, grp_nombre) |>
          unique() |>
          dplyr::filter(tpe_libelle == 'Points compl\u00e9mentaires') |>
          dplyr::pull(grp_nombre)

        if (length(pts_comp) == 0) pts_comp <- NA
      } else {
        NA
      }

    dplyr::tibble(
      `Objectifs de pêche` = tab_protocole |>
        dplyr::filter(ope_id == code_ope) |>
        dplyr::pull(obj_libelle) |>
        unique() |>
        toString(),
      `Protocole` = tab_protocole |>
        dplyr::filter(ope_id == code_ope) |>
        dplyr::pull(pro_libelle) |>
        unique() |>
        toString(),
      `Temps total (min)` = temps_peche,
      `Moyen de prospection` = tab_protocole |>
        dplyr::filter(ope_id == code_ope) |>
        dplyr::pull(mop_libelle) |>
        unique(),
      `Nombre de points standards` = nb_pts_std,
      `Nombre de points complémentaires` = nb_pts_comp,
      `Commanditaire` = tab_protocole |>
        dplyr::filter(ope_id == code_ope) |>
        dplyr::pull(commanditaire) |>
        unique(),
      `Opérateur` = tab_protocole |>
        dplyr::filter(ope_id == code_ope) |>
        dplyr::pull(operateur_peche) |>
        unique()
    ) |>
      unique() |>
      dplyr::mutate(
        Commanditaire = gsub(
          x = Commanditaire,
          "OFFICE FRANCAIS DE LA BIODIVERSITE - ",
          replacement = ""
        )
      ) |>
      dplyr::mutate(
        `Opérateur` = gsub(
          x = `Opérateur`,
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
      flextable::flextable() |>
      flextable::width(width = 0.9) |>
      flextable::align(align = 'left') |>
      flextable::bold(part = 'header') |>
      flextable::fontsize(size = 7.5, part = c("all")) |>
      flextable::hline_top(part = 'all')
  }
