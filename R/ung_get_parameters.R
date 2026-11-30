#' Parameters for a species and national model
#'
#' Returns the published coefficients and Duan correction factors for Nat1
#' (height, basal area and volume) or Nat2 (volume only).
#'
#' @param species Character vector of species common names, scientific names
#'   or codes; see [ung_species()].
#' @param model `"Nat2"` (default) or `"Nat1"`. One model per call.
#'
#' @return A data.frame with one row per requested species, in the requested
#'   order, including repeated species. Columns are the `species` code and
#'   the selected model's coefficients and Duan correction factors; see
#'   [ung_parameters] for column definitions.
#' @seealso [ung_parameters], [ung_species()], [ung_models]
#' @export
#' @examples
#' ung_get_parameters("black spruce")
#' ung_get_parameters("black spruce", model = "Nat1")
#' ung_get_parameters(c("PICE.MAR", "Pinus banksiana"), model = "Nat2")
ung_get_parameters <- function(species, model = "Nat2") {
  model <- .check_choice(model, c("Nat2", "Nat1"), "model")
  codes <- .resolve_species(species)
  columns <- if (model == "Nat1") {
    c("h10", "h11", "h12", "h20", "h21", "h22",
      "g10", "g11", "g12", "g20", "g21", "g22",
      "v1", "v2", "v3", "CDh", "CDg", "CDv")
  } else {
    c("b0", "b1", "b2", "b3", "b4", "b5", "CDv2")
  }
  parameters <- NationalModelUng2009::ung_parameters
  out <- parameters[
    match(codes, parameters$species), c("species", columns), drop = FALSE
  ]
  rownames(out) <- NULL
  out
}
