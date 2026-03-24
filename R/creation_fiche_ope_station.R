#' Création d'une/ou plusieurs fiche(s) opération(s) pour station(s)
#'
#' @param code_station_pp code station et point de prélèvement
#' @param aspe_data données ASPE  avec la fonction XXX
#' @param dossier_sortie dossier de sortie pour les fiches
#' @param auteur nom de l'auteur de la fiche
#' @param annee année souhaitée
#'
#' @return une fiche opération pour la station et l'année spécifiée au format docx
#' @export
#'
#' @importFrom rmarkdown render
#' @importFrom purrr walk
#' @importFrom cli cli_alert_info
#' @importFrom dplyr filter select distinct
#'
#' @examples
#' \dontrun{
#' create_fiche_ope_station(
#'   code_station_pp = c("03270390_005",
#'               "03270390_006")
#' )
#' }

create_fiche_ope_station <- function(
  code_station_pp,
  aspe_data,
  dossier_sortie = getwd(),
  auteur,
  annee
) {
  cli::cli_alert_info(
    "Cr\u00e9ation fiche(s) op\u00e9ration(s)"
  )

  tab_description <- aspe_data |>
    dplyr::filter(.data$ope_id %in% aspe_data$ope_id) |>
    dplyr::select("ope_id", "date_id") |>
    dplyr::distinct()

  purrr::walk(
    .progress = TRUE,
    .x = tab_description,
    .f = ~ {
      rmarkdown::render(
        input = system.file(
          "rmarkdown/templates/fiche-synthese-station/skeleton/skeleton.Rmd",
          package = "aspeValo"
        ),
        output_file = paste0(
          "Fiche_synthese_station_",
          code_station_pp,
          "_",
          annee,
          ".docx"
        ),
        output_dir = dossier_sortie,
        params = list(
          code_station = code_station_pp,
          code_ope = .x$ope_id,
          code_date = annee
        )
      )
    }
  )
}
