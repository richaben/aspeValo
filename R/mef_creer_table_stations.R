#' Mise en forme d'un tableau pour les fiches à partir de la base ASPE
#'
#' @description Cette fonction permet de créer un tableau à partir de la base ASPE, en filtrant sur les réseaux RCS, RHP et RRP, et
#'  à partir des codes station + code point de prélèvement (code_station_pp) renseignés.
#'  Des informations sont ajoutées à partir de la base ASPE : objectif, date de l'opération, intervenants.
#'
#' @param code_station_pp vecteur (optionnel) de codes stations (combinaison code station + code point de prélèvement,
#' à ajouter avec la fonction `mef_ajouter_codes_sandre_pp()`)
#'
#' @importFrom dplyr filter select as_tibble distinct
#' @importFrom aspe mef_creer_passerelle mef_ajouter_objectif mef_ajouter_ope_date mef_ajouter_intervenants
#' @importFrom rlang .data
#' @importFrom cli cli_warn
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
    aspe::mef_creer_passerelle() %>%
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

  passerelle |>
    aspe::mef_ajouter_objectif() |>
    dplyr::filter(.data$obj_libelle %in% reseaux) |>
    aspe::mef_ajouter_ope_date() |>
    aspe::mef_ajouter_intervenants() |>
    dplyr::select(
      -"operateur_ofb",
      -"commanditaire_ofb",
      -"validation_ofb",
      -dplyr::starts_with("ope_int_id_")
    ) |>
    dplyr::as_tibble() |>
    dplyr::distinct()
}
