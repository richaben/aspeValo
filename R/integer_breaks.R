#' Générateur de breaks entiers pour les axes ggplot2
#'
#' Génère une fonction de breaks qui retourne uniquement des valeurs entières,
#' utile pour les axes représentant des comptages (richesse spécifique, effectifs…).
#'
#' @param n Nombre de breaks souhaités. Par défaut `5`.
#' @param ... Arguments supplémentaires passés à [base::pretty()].
#'
#' @returns Une fonction à passer à l'argument `breaks` de
#'   `ggplot2::scale_*_continuous()`.
#' @export
#'
#' @examples
#' \dontrun{
#' ggplot2::scale_y_continuous(breaks = integer_breaks(n = 4))
#' }
integer_breaks <- function(n = 5, ...) {
  fxn <- function(x) {
    breaks <- floor(pretty(x, n, ...))
    names(breaks) <- attr(breaks, "labels")
    breaks
  }
  return(fxn)
}
