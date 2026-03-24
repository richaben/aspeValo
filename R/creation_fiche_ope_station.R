#' Création d'une/ou plusieurs fiche(s) opération(s) pour station(s)
#'
#' @param code_station_pp vecteur de codes station + point de prélèvement (ex : "03270390_005"),
#'   obtenus via [mef_creer_table_fiches()]
#' @param aspe_data tableau issu de [mef_creer_table_fiches()], contenant au minimum les colonnes
#'   `code_sta_pp`, `sta_libelle_sandre`, `ope_id`, `date_id`
#' @param dossier_sortie dossier de sortie pour les fiches (par défaut : répertoire de travail)
#' @param auteur nom de l'auteur de la fiche
#' @param annee année souhaitée (entier, ex : 2024)
#'
#' @return des fiches opération au format .docx enregistrées dans `dossier_sortie`
#' @export
#'
#' @importFrom rmarkdown render
#' @importFrom purrr pwalk
#' @importFrom cli cli_alert_info cli_alert_success cli_alert_warning
#' @importFrom dplyr filter select distinct
#' @importFrom rlang .data
#'
#' @examples
#' \dontrun{
#' aspe_data <- mef_creer_table_fiches(
#'   code_station_pp = c("03178660_005", "03271000_013")
#' )
#'create_fiche_ope_station(
#'  code_station_pp = c("03178660_005", "03271000_013"),
#'  aspe_data = df_test,
#'  dossier_sortie = "D:/fiche_synthese_test",
#'  auteur = "Service Régional Connaissance & Services Départementaux, OFB, Direction Régionale Normandie",
#'  annee = 2025
#' )
#' }

create_fiche_ope_station <- function(
  code_station_pp,
  aspe_data,
  dossier_sortie = getwd(),
  auteur,
  annee,
  quiet = TRUE
) {
  cli::cli_alert_info(
    "Cr\u00e9ation fiche(s) op\u00e9ration(s)"
  )

  tab_info <- aspe_data |>
    dplyr::filter(.data$code_sta_pp %in% code_station_pp) |>
    dplyr::select("sta_libelle_sandre", "code_sta_pp", "ope_id", "annee") |>
    dplyr::distinct()

  list_code_station_pp <- unique(tab_info$code_sta_pp)

  purrr::walk(
    .progress = TRUE,
    .x = list_code_station_pp,
    .f = ~ {
      code_station <- .x
      nom_station <- unique(tab_info$sta_libelle_sandre[
        tab_info$code_sta_pp == .x
      ])
      ope_id <- unique(tab_info$ope_id[
        tab_info$code_sta_pp == .x & tab_info$annee == annee
      ])

      rmarkdown::render(
        input = system.file(
          "rmarkdown/templates/fiche-synthese-station/skeleton/skeleton.Rmd",
          package = "aspeValo"
        ),
        output_file = paste0(
          "Fiche_synthese_station_",
          code_station,
          "_",
          # nom_station,
          # "_",
          annee,
          ".docx"
        ),
        output_dir = dossier_sortie,
        params = list(
          code_station = .x,
          code_ope = ope_id,
          code_nom_station = nom_station,
          code_auteur = auteur,
          code_annee = annee
        ),
        quiet = quiet
      )
    }
  )
}
