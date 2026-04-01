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
#' @importFrom aspe mef_creer_passerelle mef_ajouter_objectif mef_ajouter_intervenants mef_ajouter_ope_date mef_ajouter_groupe_points mef_ajouter_type_prelevement mef_ajouter_type_protocole mef_ajouter_ipr
#' @importFrom cli cli_warn cli_h1 cli_progress_step
#' @importFrom dplyr distinct filter left_join as_tibble select starts_with mutate recode rename case_when ungroup summarise group_by arrange n
#' @importFrom glue glue
#' @importFrom stats setNames
#' @importFrom tidyselect starts_with
#' @importFrom tibble lst
#'
#' @returns un dataframe au format tibble
#' @export
#'
#' @examples
#' \dontrun{
#' df <- mef_creer_table_fiches(code_station_pp = c("03178660_005"))
#' }

mef_creer_table_fiches <- function(code_station_pp = NULL) {
  cli::cli_h1("Cr\u00e9ation des donn\u00e9es pour les fiches op\u00e9rations")

  cli::cli_progress_step("table passerelle aspe")

  # filter objectifs réseaux RCS, RHP, RRP
  reseaux <- c(
    "RCS \u2013 R\u00e9seau de Contr\u00f4le de Surveillance",
    "RHP \u2013 R\u00e9seau Hydrobiologique Piscicole",
    "RRP \u2013 R\u00e9seau de R\u00e9f\u00e9rence P\u00e9renne"
  )

  passerelle <-
    aspe::mef_creer_passerelle() |>
    mef_ajouter_codes_sandre_pp()

  # filtrer sur les stations sélectionnées (code_station_pp)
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
    ) |>
      aspe::mef_ajouter_objectif() |>
      dplyr::filter(.data$obj_libelle %in% reseaux) |>
      dplyr::distinct()
  }

  ### construction du tableau `infos_stations` pour les fiches -------------

  cli::cli_progress_step("table infos de base")

  tab_info_sta <-
    passerelle |>
    dplyr::select(-c("pre_id", "lop_id")) |>
    dplyr::distinct() |>
    aspe::mef_ajouter_ope_date() |>
    dplyr::filter(.data$annee >= 2007) |>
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
        dplyr::select(
          "ope_id",
          "ope_eta_id",
          "ope_niq_id",
          "ope_commentaire"
        ) |>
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
          statut_donnee = glue::glue("{ope_eta_id} ({ope_niq_id})")
        )
    )

  ### construction du tableau protocole pour les fiches -------------

  cli::cli_progress_step("table protocole")

  tab_protocole <-
    passerelle |>
    aspe::mef_ajouter_ope_date() |>
    dplyr::filter(.data$annee >= 2007) |>
    dplyr::select(
      "code_sta_pp",
      "sta_libelle_sandre",
      "ope_id",
      "pre_id",
      "annee"
    ) |>
    unique() |>
    aspe::mef_ajouter_intervenants() |>
    dplyr::select(
      -"operateur_ofb",
      -"commanditaire_ofb",
      -"validation_ofb",
      -tidyselect::starts_with("ope_int_id")
    ) |>
    aspe::mef_ajouter_objectif() |>
    aspe::mef_ajouter_type_protocole() |>
    # jointure operation peche + moyen prospection
    dplyr::left_join(
      y = operation_description_peche |>
        dplyr::rename(ope_id = "odp_ope_id", mop_id = "odp_mop_id")
    ) |>
    dplyr::left_join(
      y = ref_moyen_prospection |>
        dplyr::select("mop_id", "mop_libelle")
    ) |>
    dplyr::select(-"mop_id") |>
    aspe::mef_ajouter_type_prelevement() |>
    aspe::mef_ajouter_groupe_points() |>
    dplyr::left_join(passage, by = c('pre_id' = 'pas_id')) |>
    dplyr::mutate(
      grp_tgp_id = dplyr::recode(
        .data$grp_tgp_id,
        !!!setNames(
          ref_type_groupe_points$tgp_libelle,
          ref_type_groupe_points$tgp_id
        )
      ),
      tpe_libelle = dplyr::case_when(
        .data$tpe_libelle == 'Passage' ~ paste0(
          .data$tpe_libelle,
          '#',
          .data$pas_numero
        ),
        .data$tpe_libelle == 'Groupe de points' ~ .data$grp_tgp_id,
        TRUE ~ .data$tpe_libelle
      ),
      odp_mom_id = dplyr::recode(
        .data$odp_mom_id,
        !!!setNames(ref_modele_materiel$mom_libelle, ref_modele_materiel$mom_id)
      )
    ) |>
    dplyr::mutate(
      odp_ted_id = dplyr::recode(
        .data$odp_ted_id,
        !!!setNames(ref_tendance_debit$ted_libelle, ref_tendance_debit$ted_id)
      ),
      odp_tur_id = dplyr::recode(
        .data$odp_tur_id,
        !!!setNames(ref_turbidite$tur_libelle, ref_turbidite$tur_id)
      ),
      odp_coh_id = dplyr::recode(
        .data$odp_coh_id,
        !!!setNames(
          ref_condition_hydrologique$coh_libelle,
          ref_condition_hydrologique$coh_id
        )
      )
    ) |>
    dplyr::left_join(
      operation_donnees_environnementales |>
        dplyr::select(ope_id = "ode_ope_id", "ode_profondeur_moyenne_station")
    ) |>
    dplyr::left_join(
      operation |>
        dplyr::select(
          "ope_id",
          "ope_section_mouillee",
          "ope_durete_totale",
          "ope_surface_calculee"
        )
    )

  ### construction du tableau `temps de peche` pour les fiches -------------
  cli::cli_progress_step("table infos peche")

  tps_passage_peche <-
    prelevement_elementaire |>
    dplyr::rename(ope_id = "pre_ope_id") |>
    dplyr::filter(.data$ope_id %in% unique(tab_protocole$ope_id)) |>
    dplyr::arrange(.data$ope_id, .data$pre_id) |>
    dplyr::group_by(.data$ope_id) |>
    dplyr::summarise(
      tps_total = sum(.data$pre_duree),
      nb_passage = dplyr::n()
    ) |>
    dplyr::ungroup()

  ### construction du tableau `description stationnelle` pour les fiches -------------
  cli::cli_progress_step("table infos facies & habitats")

  tab_morpho_facies <-
    passerelle |>
    dplyr::select("code_sta_pp", "sta_libelle_sandre", "ope_id") |>
    unique() |>
    mef_ajouter_facies()

  ### construction du tableau `description stationnelle` pour les fiches -------------

  tab_morpho_habitat <-
    passerelle |>
    dplyr::select("code_sta_pp", "sta_libelle_sandre", "ope_id") |>
    dplyr::distinct() |>
    mef_ajouter_habitat() |>
    dplyr::select(
      -"ode_profondeur_moyenne_station",
      -"hab_tys_id_vegetation_aquatique"
    )

  ### construction du tableau `peuplement` pour les fiches -------------
  cli::cli_progress_step("table infos peuplement")

  tab_peuplement <-
    passerelle |>
    aspe::mef_ajouter_ope_date() |>
    dplyr::filter(.data$annee >= 2007) |>
    # jointure lot poissons
    dplyr::left_join(
      y = lot_poissons |>
        dplyr::select(
          "lop_id",
          esp_id = "lop_esp_id",
          "lop_effectif",
          "lop_poids",
          "lop_poids_estime"
        )
    ) |>
    # jointure noms esp
    dplyr::left_join(
      y = ref_espece |>
        dplyr::select("esp_id", "esp_code_alternatif", "esp_nom_commun")
    ) |>
    # remove esp_id
    dplyr::select(-"esp_id") |>
    dplyr::select(
      "code_sta_pp",
      "sta_libelle_sandre",
      "ope_id",
      "annee",
      "pre_id",
      "lop_id",
      "esp_code_alternatif",
      "esp_nom_commun",
      "lop_effectif",
      "lop_poids",
      "lop_poids_estime"
    ) |>
    dplyr::distinct()

  ### construction du tableau `peuplement historique mesure_indiv` pour les fiches -------------
  cli::cli_progress_step("table infos historique peuplement")

  tab_peuplement_historique <-
    tab_peuplement |>
    #dplyr::filter(between(annee, 2007, annee_selection_ope-1)) |>
    dplyr::select(
      "code_sta_pp",
      "sta_libelle_sandre",
      "annee",
      "ope_id",
      "lop_id",
      "esp_code_alternatif",
      "esp_nom_commun"
    ) |>
    dplyr::left_join(
      y = mesure_individuelle |> dplyr::rename(lop_id = "mei_lop_id")
    )

  ### construction du tableau `IPR` pour les fiches -------------
  cli::cli_progress_step("table IPR")

  col_ipr <- setNames(
    c("#1f78b4", "#b2df8a", "#ffff33", "#ff7f00", "#e41a1c"),
    c("Tr\u00e8s bon", 'Bon', 'Moyen', 'M\u00e9diocre', 'Mauvais')
  )

  tab_ipr_operation <-
    passerelle |>
    aspe::mef_ajouter_ope_date() |>
    dplyr::filter(.data$annee >= 2007) |>
    dplyr::select("code_sta_pp", "sta_libelle_sandre", "ope_id", "annee") |>
    dplyr::distinct() |>
    (\(x) aspe::mef_ajouter_ipr(passerelle = x))() |>
    unique() |>
    dplyr::left_join(classe_ipr) |>
    dplyr::mutate(
      col_ipr_classe = dplyr::recode(.data$cli_libelle, !!!col_ipr),
      cli_libelle = factor(
        .data$cli_libelle,
        ordered = TRUE,
        levels = c("Tr\u00e8s bon", "Bon", "Moyen", "M\u00e9diocre", "Mauvais")
      )
    )

  col_ipr_classe <-
    classe_ipr %>%
    dplyr::filter(
      .data$cli_altitude_min != 500 | is.na(.data$cli_altitude_min)
    ) %>%
    dplyr::select(
      "cli_classe",
      "cli_libelle",
      "cli_borne_inf",
      "cli_borne_sup"
    ) %>%
    unique() %>%
    dplyr::mutate(
      col_ipr_classe = dplyr::recode(cli_libelle, !!!col_ipr),
      cli_libelle = factor(
        cli_libelle,
        ordered = T,
        levels = c("Tr\u00e8s bon", "Bon", "Moyen", "M\u00e9diocre", "Mauvais")
      )
    ) %>%
    dplyr::mutate(
      cli_borne_sup = dplyr::case_when(
        cli_borne_sup == 99 ~ 60,
        TRUE ~ cli_borne_sup
      )
    )

  ### construction du tableau `IPR data var envi` pour les fiches -------------

  tab_data_calcul_ipr <-
    operation_ipr |>
    dplyr::filter(.data$opi_ope_id %in% unique(passerelle$ope_id)) |>
    dplyr::select(
      "ope_id" = "opi_ope_id",
      "opi_param_alt",
      "opi_param_sbv",
      "opi_param_bassin",
      "opi_param_ds",
      "opi_param_tjanvier",
      "opi_param_tjuillet",
      "opi_param_surf",
      "opi_param_lar",
      "opi_param_prof",
      "opi_param_pent",
      "opi_date_execution",
      "opi_version_script"
    ) |>
    dplyr::rename(
      "Altitude (m)" = "opi_param_alt",
      "Surface du bassin versant amont (km\u00b2)" = "opi_param_sbv",
      "Unit\u00e9 hydrographique" = "opi_param_bassin",
      "Distance \u00e0 la source (km)" = "opi_param_ds",
      "Temp\u00e9rature moyenne en janvier (\u00b0C)" = "opi_param_tjanvier",
      "Temp\u00e9rature moyenne en juillet (\u00b0C)" = "opi_param_tjuillet",
      "Surface \u00e9chantillonn\u00e9e (m\u00b2)" = "opi_param_surf",
      "Largeur de la lame d'eau (m)" = "opi_param_lar",
      "Profondeur moyenne de la station (m)" = "opi_param_prof",
      "Pente IGN du cours d'eau (\u2030)" = "opi_param_pent",
      "Date de calcul de l'IPR" = "opi_date_execution",
      "Version du SEEE utilis\u00e9e" = "opi_version_script"
    )

  ### Tableau proba IPR
  tab_ipr_proba <-
    probabilite_presence_ipr |>
    dplyr::filter(.data$ppi_opi_ope_id %in% unique(passerelle$ope_id)) |>
    dplyr::rename(ope_id = "ppi_opi_ope_id", esp_id = "ppi_esp_id") |>
    dplyr::left_join(
      y = ref_espece |>
        dplyr::select("esp_id", "esp_code_alternatif", "esp_nom_commun")
    ) |>
    dplyr::mutate(
      esp_code_alternatif2 = paste0(
        .data$esp_nom_commun,
        " (",
        .data$esp_code_alternatif,
        ")"
      )
    ) |>
    dplyr::left_join(
      passerelle |>
        dplyr::select("ope_id", "sta_libelle_sandre", "code_sta_pp") |>
        dplyr::distinct()
    ) |>
    dplyr::mutate(
      label_station = glue::glue(
        "Station n\u00b0{.data$code_sta_pp} -\n{.data$sta_libelle_sandre}"
      )
    ) |>
    dplyr::mutate(
      presence = ifelse(
        test = (.data$ppi_param_effectif > 0),
        yes = "Pr\u00e9sence",
        no = "Absence"
      )
    ) |>
    aspe::mef_ajouter_ope_date()

  tibble::lst(
    tab_info_sta,
    tab_protocole,
    tab_morpho_facies,
    tab_morpho_habitat,
    tps_passage_peche,
    tab_peuplement,
    tab_peuplement_historique,
    tab_ipr_operation,
    tab_data_calcul_ipr,
    tab_ipr_proba,
    col_ipr_classe
  )
}
