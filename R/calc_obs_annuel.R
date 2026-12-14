#' Compter les observations OISON par année, régions et types d'observations
#'
#' Compte le nombre d'observations distinctes (`observation_id`) par année,
#' type d'observation et région, sur une période donnée.
#'
#' @param df_obs tableau des observations OISON (taxons, milieux).
#' @param annee_min,annee_max Années (entiers) de début et de fin de la
#'   période, incluses.
#'
#' @importFrom cli cli_abort
#' @importFrom dplyr filter between summarise n_distinct arrange desc mutate
#' @importFrom rlang is_scalar_integerish
#'
#' @return Un dataframe au format tibble avec les colonnes `annee`, `type_obs`,
#'   `code_insee_de_la_region`, `nom_reg` et `n` (nombre d'observations),
#'   `n_tot` (nombre total d'observation)
#'
#' @export
#'
#' @examples
#' \dontrun{
#' bilan_obs_annuel <- calc_obs_annuel(df_obs, annee_min = 2020, annee_max = 2025)
#' }
#'
calc_obs_annuel <- function(df_obs, annee_min, annee_max) {
  verifier_colonnes(
    df_obs,
    c("annee", "type_obs", "observation_id", "code_insee_de_la_region", "nom_reg")
  )
  if (!rlang::is_scalar_integerish(annee_min) || !rlang::is_scalar_integerish(annee_max)) {
    cli::cli_abort("{.arg annee_min} et {.arg annee_max} doivent \u00eatre des ann\u00e9es (un entier chacune).")
  }
  if (annee_min > annee_max) {
    cli::cli_abort("{.arg annee_min} ({annee_min}) doit \u00eatre inf\u00e9rieure ou \u00e9gale \u00e0 {.arg annee_max} ({annee_max}).")
  }

  df_obs %>%
    dplyr::filter(dplyr::between(.data$annee, annee_min, annee_max)) %>%
    dplyr::summarise(
      n = dplyr::n_distinct(.data$observation_id),
      .by = c("annee", "type_obs", "code_insee_de_la_region", "nom_reg")
    ) %>%
    dplyr::arrange(dplyr::desc(.data$annee), .data$type_obs, dplyr::desc(.data$n))
}
