#' Ajouter l'année d'observation
#'
#' Ajoute une colonne `annee` (entier) calculée à partir de la colonne `date`,
#' placée juste avant celle-ci.
#'
#' @param df Un data frame contenant une colonne `date` (classe `Date` ou
#'   `POSIXct`).
#'
#' @importFrom rlang .data
#'
#' @return `df` avec une colonne supplémentaire `annee`.
#' @noRd

add_annee_obs <- function(df) {
  dplyr::mutate(
    df,
    annee = as.integer(format(.data$date, "%Y")),
    .before = "date"
  )
}

#' Vérifier la présence de colonnes dans un dataframe
#'
#' Le message d'erreur reprend le nom de l'objet passé à la fonction
#' et lui attribue l'erreur.
#'
#' @param df Un data frame.
#' @param colonnes Vecteur de noms de colonnes attendues.
#'
#' @importFrom cli cli_abort
#' @importFrom rlang caller_env as_label
#'
#' @return `df`, invisiblement. Erreur si des colonnes manquent.
#' @noRd

verifier_colonnes <- function(df, colonnes) {
  env <- rlang::caller_env()
  arg <- rlang::as_label(do.call(substitute, list(substitute(df), env)))

  if (!is.data.frame(df)) {
    cli::cli_abort("{.arg {arg}} doit \u00eatre un data frame.", call = env)
  }
  manquantes <- setdiff(colonnes, names(df))
  if (length(manquantes) > 0) {
    cli::cli_abort(
      "{.arg {arg}} ne contient pas la colonne{?s} {.field {manquantes}}.",
      call = env
    )
  }
  invisible(df)
}

#' Fusionner les régions PACA et Corse
#'
#' Regroupe Provence-Alpes-Côte d'Azur (93) et la Corse (94) sous un même
#' libellé `"PACA-Corse"` et un même code `"93,94"`.
#'
#' @param df Un data frame contenant les colonnes `code_insee_de_la_region` et
#'   `nom_reg`.
#'
#' @importFrom dplyr mutate if_else
#'
#' @return `df` avec les colonnes `code_insee_de_la_region` et `nom_reg`
#'   modifiées.
#' @noRd

mef_reg_pacac <- function(df) {
  df %>%
    dplyr::mutate(
      code_insee_de_la_region = as.character(.data$code_insee_de_la_region),
      est_paca_corse = .data$code_insee_de_la_region %in% c("93", "94"),
      nom_reg = dplyr::if_else(.data$est_paca_corse, "PACA-Corse", .data$nom_reg),
      code_insee_de_la_region = dplyr::if_else(
        .data$est_paca_corse,
        "93,94",
        .data$code_insee_de_la_region
      ),
      est_paca_corse = NULL
    )
}

#' Mettre en forme un tableau d'observations OISON
#'
#' @param df data frame ou `sf` des observations.
#' @param type_obs Libellé du type d'observation (`"taxons"` ou `"milieux"`).
#' @param fusion_paca_corse, si TRUE fusionne les régions PACA et Corse.
#'
#' @importFrom cli cli_abort
#' @importFrom dplyr select all_of as_tibble mutate distinct
#' @importFrom rlang caller_arg
#' @importFrom sf st_drop_geometry
#'
#' @return Un dataframe au format tibble sans géométrie
#' @noRd

mef_obs_oison <- function(df, type_obs, fusion_paca_corse) {
  colonnes <- c(
    "observation_id", "date", "nom", "prenom",
    "code_insee_de_la_region", "nom_reg"
  )

  if (!is.data.frame(df)) {
    cli::cli_abort(
      "{.arg {rlang::caller_arg(df)}} doit \u00eatre un data frame, pas {.obj_type_friendly {df}}."
    )
  }

  verifier_colonnes(df, colonnes)

  # manquantes <- setdiff(colonnes, names(df))
  # if (length(manquantes) > 0) {
  #   cli::cli_abort(c(
  #     "{.arg {rlang::caller_arg(df)}} ne contient pas toutes les colonnes attendues.",
  #     "x" = "Colonne{?s} manquante{?s} : {.field {manquantes}}."
  #   ))
  # }

  if (inherits(df, "sf")) {
    df <- sf::st_drop_geometry(df)
  }

  df <- df %>%
    dplyr::select(dplyr::all_of(colonnes)) %>%
    add_annee_obs()

  if (fusion_paca_corse) {
    df <- mef_reg_pacac(df)
  }

  df %>%
    dplyr::distinct() %>%
    dplyr::mutate(type_obs = type_obs, .before = 1) %>%
    dplyr::as_tibble()
}


