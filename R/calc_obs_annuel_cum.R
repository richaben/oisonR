#' Cumuler les observations OISON sur la période
#'
#' Additionne les effectifs annuels par type d'observation et par région, et
#' calcule le total des deux types (taxons + milieux) pour chaque région.
#'
#' @param df_obs Tableau issu de [calc_obs_annuel()].
#'
#' @return Un dataframe au format tibble avec les colonnes `type_obs`, `code_insee_de_la_region`,
#'   `nom_reg`, `n` (observations du type sur la période), `n_tot` (total
#'   taxons + milieux de la région), `annee_min` et `annee_max` (années
#'   présentes dans les données), trié par `n_tot` décroissant.
#'
#' @seealso [plot_bilan_oison_reg()] pour représenter ce bilan.
#' @export
#'
#' @examples
#' \dontrun{
#' bilan_obs_annuel <- calc_obs_annuel(df_obs, annee_min = 2020, annee_max = 2025)
#' bilan_cumul <- calc_obs_annuel_cum(bilan_annuel)
#' }
calc_obs_annuel_cum <- function(df_obs) {
  verifier_colonnes(
    df_obs,
    c("annee", "type_obs", "code_insee_de_la_region", "nom_reg", "n")
  )
  if (nrow(df_obs) == 0) {
    cli::cli_abort("{.arg df_obs} est vide : aucune observation sur la p\u00e9riode.")
  }

  periode <- range(df_obs$annee)

  df_obs %>%
    dplyr::summarise(
      n = sum(.data$n),
      .by = c("type_obs", "code_insee_de_la_region", "nom_reg")
    ) %>%
    dplyr::mutate(
      n_tot = sum(.data$n),
      .by = c("code_insee_de_la_region", "nom_reg")
    ) %>%
    dplyr::mutate(annee_min = periode[[1]], annee_max = periode[[2]]) %>%
    dplyr::arrange(dplyr::desc(.data$n_tot), .data$type_obs)
}
