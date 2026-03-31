#' Mise en forme tableau matériel opération
#'
#' @param code_ope numéro de l'opération pour filtre
#' @param df_tab_protocole dataframe `tab_protocole` généré avec la fonction `mef_creer_table_fiches()`
#'
#' @returns un tableau au format flextable
#' @export
#'
#' @importFrom dplyr filter select mutate across everything if_else
#' @importFrom rlang .data
#' @importFrom flextable flextable width align bold fontsize hline_top
#'
#' @examples
#' \dontrun{
#' tab_materiel_ope(
#'   code_ope = 4969,
#'   df_tab_protocole = tab_protocole)
#' }
#'
tab_materiel_ope <-
  function(code_ope, df_tab_protocole) {
    df_tab_protocole |>
      dplyr::filter(.data$ope_id == code_ope) |>
      dplyr::select(
        "Nombre d\'anodes" = "odp_nombre_anodes",
        "Nombre d\'\u00e9puisettes" = "odp_nombre_epuisettes",
        "Mod\u00e8le du mat\u00e9riel" = "odp_mom_id",
        "Tension (V)" = "odp_tension",
        "Intensit\u00e9 (A)" = "odp_intensite",
        "Puissance (kVA)" = "odp_puissance"
      ) |>
      unique() |>
      dplyr::mutate(dplyr::across(
        dplyr::everything(),
        ~ dplyr::if_else(is.na(.x), "-", as.character(.x))
      )) |>
      flextable::flextable() %>%
      flextable::width(width = 0.8) %>%
      flextable::align(align = 'left') %>%
      flextable::bold(part = 'header') %>%
      flextable::fontsize(size = 7.5, part = c("all")) %>%
      flextable::hline_top(part = 'all') #%>% autofit()
  }

# tab_materiel_ope(
#   code_ope = 3998,
#   df_tab_protocole = tab_protocole
# )
