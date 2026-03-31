#' Mise en forme du tableau conditions pêche
#'
#' @param code_ope numéro de l'opération pour filtre
#' @param df_tab_protocole dataframe `tab_protocole` généré avec la fonction `mef_creer_table_fiches()`
#'
#' @returns un tableau au format flextable
#' @export
#'
#' @importFrom dplyr mutate select filter across everything if_else
#' @importFrom flextable width flextable align bold fontsize hline_top
#'
#' @examples
#' \dontrun{
#' tab_condition_peche_ope(
#'   code_ope = 4969,
#'   df_tab_protocole = tab_protocole)
#' }

tab_condition_peche_ope <- function(code_ope, df_tab_protocole) {
  df_tab_protocole |>
    dplyr::filter(.data$ope_id == code_ope) |>
    dplyr::select(
      "Hydrologie" = "odp_coh_id",
      "Turbidit\u00e9" = "odp_tur_id",
      "Temp\u00e9rature de l\'eau (\u00b0C)" = "odp_temperature_instantanee",
      "Conductivit\u00e9 (\u00b5S/cm)" = "odp_conductivite",
      "Tendance du d\u00e9bit" = "odp_ted_id",
      "Longueur prospect\u00e9e (m)" = "odp_longueur",
      "Largeur de la lame d\'eau (m)" = "odp_largeur_lame_eau",
      "Surface \u00e9chantillonn\u00e9e (m\u00b2)" = "ope_surface_calculee",
      "Profondeur moyenne de la station (m)" = "ode_profondeur_moyenne_station",
      "Section mouill\u00e9e (m\u00b2)" = "ope_section_mouillee",
      "Duret\u00e9 (mg/L)" = "ope_durete_totale"
    ) |>
    unique() |>
    dplyr::mutate(dplyr::across(
      dplyr::everything(),
      ~ dplyr::if_else(is.na(.x), "-", as.character(.x))
    )) |>
    flextable::flextable() |>
    flextable::width(width = 0.65) %>%
    #flextable::add_header_lines(values = "Conditions de p\u00eache") %>%
    flextable::align(align = 'left') %>%
    flextable::bold(part = 'header') %>%
    #flextable::bg(bg = "pink", part = "header") %>%
    flextable::fontsize(size = 7.5, part = c("all")) %>%
    flextable::hline_top(part = 'all') #%>% autofit()
}
