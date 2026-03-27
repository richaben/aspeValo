#' Tableau de localisation d'une station
#'
#' @description Crée un tableau `flextable` décrivant la localisation et les informations
#'   administratives d'une station, à partir des données issues de [mef_creer_table_fiches()].
#'   Destiné à être inclus dans le skeleton.Rmd (section *Informations sur la station*).
#'
#' @param data un dataframe filtré sur une opération, issu de [mef_creer_table_fiches()].
#'   Dans le skeleton.Rmd, correspond à :
#'   `aspe_data |> dplyr::filter(.data$ope_id == params$code_ope)`
#'
#' @return un objet `flextable`
#' @export
#'
#' @importFrom dplyr select distinct mutate across where
#' @importFrom tidyr pivot_longer replace_na
#' @importFrom tibble rownames_to_column
#' @importFrom flextable flextable delete_part width align bold fontsize hline_top autofit
#'
#' @examples
#' \dontrun{
#' aspe_data <- mef_creer_table_fiches(code_station_pp = "03270390_005")
#' tab_base <- aspe_data |> dplyr::filter(.data$ope_id == 92458)
#' tab_localisation_station(data = tab_base)
#' }

tab_localisation_station <- function(data) {
  data |>
    dplyr::select(
      "R\u00e9gion"                                    = "reg_libelle",
      "D\u00e9partement"                               = "dep_libelle",
      "Commune"                                        = "com_libelle",
      "Bassin hydrographique"                          = "bas_libelle_sandre",
      "Cours d'eau"                                    = "enh_libelle_sandre",
      "Code de l'entit\u00e9 hydrographique"           = "enh_code_sandre",
      "Code Sandre station"                            = "sta_code_sandre",
      "Nom de la station"                              = "sta_libelle_sandre",
      "Code Sandre point de pr\u00e9l\u00e8vement"     = "code_sandre_pp",
      "Syst\u00e8me projection coordonn\u00e9es"       = "typ_libelle",
      "Coordonn\u00e9es X de la station"               = "sta_coordonnees_x",
      "Coordonn\u00e9es Y de la station"               = "sta_coordonnees_y",
      "Coordonn\u00e9es X du point de pr\u00e9l\u00e8vement" = "pop_coordonnees_x",
      "Coordonn\u00e9es Y du point de pr\u00e9l\u00e8vement" = "pop_coordonnees_y",
      "Localisation pr\u00e9cise station"              = "sta_localisation_precise"
    ) |>
    dplyr::distinct() |>
    dplyr::mutate(
      dplyr::across(where(is.numeric) | where(is.factor), as.character)
    ) |>
    dplyr::mutate(
      dplyr::across(dplyr::everything(), ~tidyr::replace_na(., "-"))
    ) |>
    tibble::rownames_to_column("rownb") |>
    tidyr::pivot_longer(
      !rownb,
      names_to = "Variables",
      values_to = "Valeur",
      values_transform = list(Valeur = as.character)
    ) |>
    dplyr::select(-"rownb") |>
    flextable::flextable() |>
    flextable::delete_part(part = "header") |>
    flextable::width(width = c(3.5, 2.5)) |>
    flextable::align(align = "left") |>
    flextable::bold(j = 1) |>
    flextable::fontsize(size = 9.5, part = "all") |>
    flextable::hline_top(part = "all") |>
    flextable::autofit()
}
