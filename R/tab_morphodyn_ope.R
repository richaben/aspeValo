#' Mise en forme tableau morphodynamique station opération
#'
#' @param code_ope numéro de l'opération pour filtre
#' @param df_tab_morpho_facies dataframe `tab_morpho_facies` généré avec la fonction `mef_creer_table_fiches()`
#'
#' @returns un tableau au format flextable
#' @export
#'
#' @importFrom dplyr mutate select filter across everything if_else
#' @importFrom flextable width flextable align bold fontsize
#'
#' @examples
#' \dontrun{
#' tab_morphodyn_ope(
#'   code_ope = 4969,
#'   df_tab_protocole = tab_morpho_facies)
#' }

tab_morphodyn_ope <-
  function(code_ope, df_tab_morpho_facies) {
    df_tab_morpho_facies |>
      dplyr::filter(.data$ope_id == code_ope) |>
      unique() %>%
      dplyr::select(
        "Type d\'\u00e9coulement" = "fac_tyf_id",
        "Imp. relative (%)" = "fac_importance_relative",
        "Prof. moy. (m)" = "fac_profondeur_moyenne",
        "Granulom\u00e9trie dominante" = "fac_gra_id_dominante",
        "Granulom\u00e9trie accessoire" = "fac_gra_id_accessoire",
        "Type de colmatage" = "fac_tyc_id",
        "V\u00e9g\u00e9tation dominante" = "fac_ved_id",
        "Recouvrement v\u00e9g\u00e9tation (%)" = "fac_recouvrement_vegetation"
      ) %>%
      dplyr::mutate(dplyr::across(
        dplyr::everything(),
        ~ dplyr::if_else(is.na(.x), "-", as.character(.x))
      )) %>%
      flextable::flextable() %>%
      flextable::align(align = 'center') %>%
      flextable::bold(part = 'header') %>%
      flextable::width(width = c(rep(0.9, 8))) %>%
      flextable::fontsize(size = 7.5, part = c("all"))
  }
