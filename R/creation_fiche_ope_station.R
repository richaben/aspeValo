#' Création d'une/ou plusieurs fiche(s) opération(s) pour station(s)
#'
#' @description Nouvelle version avec option de conversion en PDF.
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
#' @param rangement si `TRUE`, organise les fiches dans des sous-dossiers par département INSEE
#'   (ex : `dossier_sortie/50/` pour les stations du département 50). Le code département est
#'   récupéré depuis la colonne `com_dep_code_insee` de `tab_info_sta` dans `aspe_data`.
#' @param folder_qgis_map sous-dossier pour les cartos qgis de localisation stations
#' @param folder_region_map sous-dossier pour les cartos localisation stations région
#'
#' @returns des fiches opération au format .docx (et .pdf si `convert_pdf = TRUE`) enregistrées dans `dossier_sortie`.
#'   Si `rangement = TRUE`, les .docx sont rangés dans des sous-dossiers par département.
#'   Les fichiers PDF sont placés dans un sous-dossier `pdf/` de `dossier_sortie` (structure départementale conservée si `rangement = TRUE`).
#' @export
#'
#' @importFrom rlang .data
#' @importFrom cli cli_h1 cli_alert_info cli_alert_warning cli_process_start cli_process_done cli_process_failed
#' @importFrom docxtractr convert_to_pdf
#' @importFrom dplyr distinct select filter
#' @importFrom glue glue
#' @importFrom purrr compact map walk
#' @importFrom rmarkdown render
#'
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
#'  convert_pdf = TRUE,
#'  rangement = TRUE
#' )
#' }

create_fiche_ope_station <- function(
  code_station_pp,
  aspe_data,
  dossier_sortie = getwd(),
  auteur,
  annee,
  quiet = TRUE,
  convert_pdf = FALSE,
  rangement = FALSE,
  folder_qgis_map = NULL,
  folder_region_map = NULL
) {
  tab_info <- aspe_data[[1]] |>
    dplyr::filter(.data$code_sta_pp %in% code_station_pp) |>
    dplyr::select(
      "sta_libelle_sandre",
      "code_sta_pp",
      "ope_id",
      "annee",
      "ope_date",
      "com_dep_code_insee"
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

  chemins_docx <- purrr::map(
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

      dep_code <- unique(tab_info$com_dep_code_insee[
        tab_info$code_sta_pp == .x
      ])
      dossier_cible <- if (
        rangement && length(dep_code) > 0 && !is.na(dep_code[1])
      ) {
        file.path(dossier_sortie, dep_code[1])
      } else {
        dossier_sortie
      }
      dir.create(dossier_cible, showWarnings = FALSE, recursive = TRUE)

      nom_fichier <- glue::glue(
        "synthese_ope_{annee}_station_{nom_station}_({code_station})"
      )

      id <- cli::cli_process_start(
        "{.val {code_station}} - {nom_station}"
      )

      tryCatch(
        {
          rmd_env <- new.env(parent = globalenv())
          rmd_env$aspe_data <- aspe_data
          rmd_env$folder_region_map <- folder_region_map
          rmd_env$folder_qgis_map <- folder_qgis_map

          rmarkdown::render(
            input = system.file(
              "rmarkdown/templates/fiche-synthese-station/skeleton/skeleton.Rmd",
              package = "aspeValo"
            ),
            output_file = glue::glue("{nom_fichier}.docx"),
            output_dir = dossier_cible,
            params = list(
              code_station = .x,
              code_ope = ope_id,
              code_nom_station = nom_station,
              code_auteur = auteur,
              code_annee = annee,
              code_ope_date = ope_date
            ),
            envir = rmd_env,
            quiet = quiet
          )

          cli::cli_process_done(
            id = id,
            msg_done = "{.val {code_station}} - {nom_station}... fiche word OK ! \U0001f4dd"
          )

          file.path(dossier_cible, glue::glue("{nom_fichier}.docx"))
        },
        error = function(e) {
          cli::cli_process_failed(id = id)
          NULL
        }
      )
    }
  ) |>
    purrr::compact()

  if (convert_pdf && length(chemins_docx) > 0) {
    dossier_pdf <- file.path(dossier_sortie, "pdf")

    id_pdf <- cli::cli_process_start(
      "Conversion PDF de {length(chemins_docx)} fiche{?s}..."
    )

    tryCatch(
      {
        purrr::walk(
          chemins_docx,
          ~ {
            if (rangement) {
              # conserver la structure par département sous pdf/
              sous_dossier <- basename(dirname(.x))
              dossier_pdf_dep <- file.path(dossier_pdf, sous_dossier)
              dir.create(
                dossier_pdf_dep,
                showWarnings = FALSE,
                recursive = TRUE
              )
              pdf_dest <- file.path(
                dossier_pdf_dep,
                sub("\\.docx$", ".pdf", basename(.x))
              )
            } else {
              dir.create(dossier_pdf, showWarnings = FALSE, recursive = TRUE)
              pdf_dest <- file.path(
                dossier_pdf,
                sub("\\.docx$", ".pdf", basename(.x))
              )
            }
            if (file.exists(pdf_dest)) file.remove(pdf_dest)
            docxtractr::convert_to_pdf(path = .x, pdf_file = pdf_dest)
          }
        )
        cli::cli_process_done(
          id = id_pdf,
          msg_done = "Conversion PDF OK \U0001f4c4 ({length(chemins_docx)} fiche{?s} dans {.path {dossier_pdf}})"
        )
      },
      error = function(e) {
        cli::cli_process_failed(id = id_pdf)
      }
    )
  }
}
