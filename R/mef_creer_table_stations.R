#' Mise en forme d'un tableau pour les fiches à partir de la base ASPE
#'
#' @description Cette fonction permet de créer un tableau à partir de la base ASPE, en filtrant sur les réseaux RCS, RHP et RRP, et
#'  à partir des codes station + code point de prélèvement (code_station_pp) renseignés.
#'  Des informations sont ajoutées à partir de la base ASPE : objectif, date de l'opération, intervenants.
#'
#' @param code_station_pp vecteur (optionnel) de codes stations (combinaison code station + code point de prélèvement,
#' à ajouter avec la fonction `mef_ajouter_codes_sandre_pp()`)
#'
#' @importFrom rlang .data
#' @importFrom aspe mef_creer_passerelle mef_ajouter_intervenants mef_ajouter_ope_date mef_ajouter_objectif
#' @importFrom cli cli_warn
#' @importFrom dplyr filter left_join distinct as_tibble select starts_with rename mutate recode
#' @importFrom glue glue
#' @importFrom stats setNames
#'
#' @returns un dataframe au format tibble
#' @export
#'
#' @examples
#' \dontrun{
#' df <- mef_creer_table_fiches(code_station_pp = c("03178660_005"))
#' }

mef_creer_table_fiches <- function(code_station_pp = NULL) {
  reseaux <- c(
    "RCS \u2013 R\u00e9seau de Contr\u00f4le de Surveillance",
    "RHP \u2013 R\u00e9seau Hydrobiologique Piscicole",
    "RRP \u2013 R\u00e9seau de R\u00e9f\u00e9rence P\u00e9renne"
  )

  passerelle <-
    aspe::mef_creer_passerelle() |>
    mef_ajouter_codes_sandre_pp()

  # filtrer sur les stations demandees si renseignees
  if (!is.null(code_station_pp)) {
    code_stations_abs <- setdiff(code_station_pp, passerelle$code_sta_pp)
    if (length(code_stations_abs) > 0) {
      cli::cli_warn(
        c(
          "Code(s) non pr\u00e9sent(s)dans la base ASPE :",
          "i" = "{code_stations_abs}"
        )
      )
    }
    passerelle <- dplyr::filter(
      passerelle,
      .data$code_sta_pp %in% code_station_pp
    )
  }

  tab_info_sta <-
    passerelle |>
    aspe::mef_ajouter_objectif() |>
    dplyr::filter(.data$obj_libelle %in% reseaux) |>
    dplyr::select(-c("pre_id", "lop_id")) |>
    dplyr::distinct() |>
    aspe::mef_ajouter_ope_date() |>
    aspe::mef_ajouter_intervenants() |>
    dplyr::select(
      -"operateur_ofb",
      -"commanditaire_ofb",
      -"validation_ofb",
      -dplyr::starts_with("ope_int_id_")
    ) |>
    dplyr::as_tibble() |>
    dplyr::distinct() |>
    # jointure infos spatiales
    dplyr::left_join(
      station |>
        dplyr::select(
          -c(
            "sta_code_sandre",
            "sta_libelle_sandre",
            "sta_coordonnees_x",
            "sta_coordonnees_y"
          )
        ),
      by = "sta_id"
    ) |>
    dplyr::left_join(
      commune |>
        dplyr::select(-"com_statut"),
      by = c("sta_com_code_insee" = "com_code_insee")
    ) |>
    dplyr::left_join(
      departement,
      by = c("com_dep_code_insee" = "dep_code_insee")
    ) |>
    dplyr::left_join(
      region |>
        dplyr::select(-"reg_ordre_affichage"),
      by = c("dep_reg_code_insee" = "reg_code_insee")
    ) |>
    # jointure infos cours d'eau / code entite hydro
    dplyr::left_join(
      ref_entite_hydrographique |>
        dplyr::select(
          "sta_enh_id" = "enh_id",
          "enh_libelle_sandre",
          "enh_code_sandre"
        )
    ) |>
    # jointure infos point de prelevement pour faire "code_sandre_code_pp"
    dplyr::left_join(
      point_prelevement |>
        #dplyr::rename("code_sandre_pp" = "pop_code_sandre") |>
        dplyr::select(
          "pop_id",
          #"code_sandre_pp",
          "pop_coordonnees_x",
          "pop_coordonnees_y",
          "pop_lieu_dit",
          "pop_localisation_precise",
          "pop_bas_id"
        ),
      by = "pop_id"
    ) |>
    dplyr::left_join(
      ref_bassin |>
        dplyr::select(-"bas_code_sandre"),
      by = c("pop_bas_id" = "bas_id")
    ) |>

    # jointure systeme projection
    dplyr::left_join(
      ref_type_projection |>
        dplyr::select("sta_typ_id" = "typ_id", "typ_libelle")
    ) |>
    dplyr::left_join(
      operation |>
        dplyr::select("ope_id", "ope_eta_id", "ope_niq_id") |>
        dplyr::mutate(
          ope_eta_id = dplyr::recode(
            ope_eta_id,
            !!!stats::setNames(
              ref_etat_avancement$`eta_libelle`,
              ref_etat_avancement$`eta_id`
            )
          ),
          ope_niq_id = dplyr::recode(
            ope_niq_id,
            !!!stats::setNames(
              ref_niveau_qualification$`niq_libelle`,
              ref_niveau_qualification$`niq_id`
            )
          )
        ) |>
        dplyr::mutate(
          statut_donnee = glue::glue("{ope_eta_id} ({ope_niq_id})"),
          .drop = TRUE
        )
    )

  tab_info_sta
}
