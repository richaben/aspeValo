#' Création d'une/ou plusieurs fiche(s) opération(s) pour station(s)
#'
#' @description Version 2 de [create_fiche_ope_station()], avec option de conversion en PDF.
#'
#' @param code_station_pp vecteur de codes station + point de prélèvement (ex : "03270390_005"),
#'   obtenus via [mef_creer_table_fiches()]
#' @param aspe_data tableau issu de [mef_creer_table_fiches()], contenant au minimum les colonnes
#'   `code_sta_pp`, `sta_libelle_sandre`, `ope_id`, `date_id`
#' @param dossier_sortie dossier de sortie pour les fiches (par défaut : répertoire de travail)
#' @param auteur nom de l'auteur de la fiche
#' @param annee année souhaitée (entier, ex : 2024)
#' @param quiet supprime les messages de rendu de rmarkdown (par défaut : `TRUE`)
#' @param convert_pdf si `TRUE`, convertit les fiches .docx en .pdf via [docxtractr::convert_to_pdf()].
#'   Nécessite LibreOffice installé sur la machine.
#'
#' @return des fiches opération au format .docx (et .pdf si `convert_pdf = TRUE`) enregistrées dans `dossier_sortie`
#' @export
#'
#' @importFrom rmarkdown render
#' @importFrom purrr walk
#' @importFrom cli cli_h1 cli_alert_info cli_alert_warning cli_process_start cli_process_done cli_process_failed
#' @importFrom dplyr filter select distinct
#' @importFrom rlang .data
#' @importFrom glue glue
#' @importFrom docxtractr convert_to_pdf
#'
#' @examples
#' \dontrun{
#' aspe_data <- mef_creer_table_fiches(
#'   code_station_pp = c("03178660_005", "03271000_013")
#' )
#' create_fiche_ope_station(
#'  code_station_pp = c("03178660_005", "03271000_013"),
#'  aspe_data = aspe_data,
#'  dossier_sortie = "D:/fiche_synthese_test",
#'  auteur = "Service Régional Connaissance & Services Départementaux,
#'   OFB, Direction Régionale Normandie",
#'  annee = 2025,
#'  convert_pdf = TRUE
#' )
#' }

create_fiche_ope_station <- function(
  code_station_pp,
  aspe_data,
  dossier_sortie = getwd(),
  auteur,
  annee,
  quiet = TRUE,
  convert_pdf = FALSE
) {
  tab_info <- aspe_data |>
    dplyr::filter(.data$code_sta_pp %in% code_station_pp) |>
    dplyr::select(
      "sta_libelle_sandre",
      "code_sta_pp",
      "ope_id",
      "annee",
      "ope_date"
    ) |>
    dplyr::distinct()

  codes_manquants <- setdiff(code_station_pp, tab_info$code_sta_pp)
  list_code_station_pp <- unique(tab_info$code_sta_pp)

  cli::cli_h1("Fiche(s) op\u00e9ration(s) - {annee}")
  cli::cli_alert_info(
    "{length(list_code_station_pp)} fiche{?s} \u00e0 g\u00e9n\u00e9rer"
  )

  if (length(codes_manquants) > 0) {
    cli::cli_alert_warning(
      "Code{?s} station introuvable{?s} dans les donn\u00e9es : {.val {codes_manquants}}"
    )
  }

  purrr::walk(
    .x = list_code_station_pp,
    .f = ~ {
      code_station <- .x
      nom_station <- unique(tab_info$sta_libelle_sandre[
        tab_info$code_sta_pp == .x
      ])
      ope_id <- unique(tab_info$ope_id[
        tab_info$code_sta_pp == .x & tab_info$annee == annee
      ])
      ope_date <-
        unique(tab_info$ope_date[
          tab_info$code_sta_pp == .x & tab_info$annee == annee
        ]) |>
        format("%d/%m/%Y")

      nom_fichier <- glue::glue(
        "synthese_ope_{annee}_station_{nom_station}_({code_station})"
      )

      id <- cli::cli_process_start(
        "{.val {code_station}} - {nom_station}"
      )

      tryCatch(
        {
          rmarkdown::render(
            input = system.file(
              "rmarkdown/templates/fiche-synthese-station/skeleton/skeleton.Rmd",
              package = "aspeValo"
            ),
            output_file = glue::glue("{nom_fichier}.docx"),
            output_dir = dossier_sortie,
            params = list(
              code_station = .x,
              code_ope = ope_id,
              code_nom_station = nom_station,
              code_auteur = auteur,
              code_annee = annee,
              code_ope_date = ope_date
            ),
            quiet = quiet
          )

          cli::cli_process_done(
            id = id,
            msg_done = "{.val {code_station}} - {nom_station}... fiche word OK ! \U0001f4dd"
          )

          if (convert_pdf) {
            chemin_docx <- file.path(
              dossier_sortie,
              glue::glue("{nom_fichier}.docx")
            )
            chemin_pdf <- file.path(
              dossier_sortie,
              glue::glue("{nom_fichier}.pdf")
            )
            docxtractr::convert_to_pdf(
              path = chemin_docx,
              pdf_file = chemin_pdf
            )
            cli::cli_alert_success(
              "{.val {code_station}} - {nom_station}... conversion PDF OK !"
            )
          }
        },
        error = function(e) {
          cli::cli_process_failed(id = id)
        }
      )
    }
  )
}
