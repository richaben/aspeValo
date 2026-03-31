#' Mise en forme tableau habitats station opération
#'
#' @param code_ope numéro de l'opération pour filtre
#' @param df_tab_habitats dataframe `tab_morpho_habitat` généré avec la fonction `mef_creer_table_fiches()`
#'
#' @returns un tableau au format flextable
#' @export
#'
#' @importFrom dplyr mutate select filter across everything if_else
#' @importFrom flextable width flextable align bold fontsize add_header_row
#'
#' @examples
#' \dontrun{
#' tab_habitats_ope(
#'   code_ope = 4969,
#'   df_tab_protocole = tab_morpho_habitat)
#' }

tab_habitats_ope <-
  function(code_ope, df_tab_habitats) {
    df_tab_habitats |>
      dplyr::filter(.data$ope_id == code_ope) |>
      unique() %>%
      dplyr::select(
        "Sinuosit\u00e9" = "hab_sin_id",
        "Ombrage" = "hab_omr_id",
        "Trous, Fosses" = "hab_tya_id_trous_fosses",
        "Sous-berges" = "hab_tya_id_sous_berges",
        "Abris rocheux" = "hab_tya_id_abris_rocheux",
        "Emb\u00e2cles, Souches" = "hab_tya_id_embacles_souches",
        "Abri v\u00e9g\u00e9tal aquatique" = "hab_tya_id_abri_vegetal_aquatique",
        "V\u00e9g\u00e9tation rivulaire" = "hab_tya_id_vegetation_bordure"
      ) %>%
      dplyr::mutate(dplyr::across(
        dplyr::everything(),
        ~ dplyr::if_else(is.na(.x), "-", as.character(.x))
      )) %>%
      flextable::flextable() %>%
      flextable::align(align = 'center') %>%
      flextable::width(width = c(1, 1, rep(0.8, 6))) %>%
      flextable::add_header_row(
        colwidths = c(2, 6),
        values = c("Abris pour les poissons", "Type d\'abris")
      ) %>%
      flextable::bold(part = 'header') %>%
      flextable::fontsize(size = 7.5, part = c("all"))
  }

