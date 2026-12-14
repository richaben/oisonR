#' Graphique de l'évolution annuelle du nombre d'observations OISON pour une région
#'
#' Evolution des observations (taxons, milieux) au cours du temps
#' pour la région choisie.
#'
#' @param bilan_annuel dataframe issu de [oisonR::calc_obs_annuel()]
#' @param region Nom de la région, tel qu'il figure dans la colonne `nom_reg`.
#' @param interactif Booléen. Si `FALSE` (défaut), renvoie un objet `ggplot`. Si
#'   `TRUE`, renvoie un widget `girafe` (nécessite le package 'ggiraph').
#' @param titre Titre du graphique. Par défaut,
#'   un titre décrivant la région et la période, avec les types d'observation
#'   en couleur.
#' @param afficher_source Booléen. Si `TRUE` (défaut), affiche la source
#'   « Source : OFB - OISON (date du jour) » en bas du graphique.
#' @param largeur,hauteur Dimensions du graphique interactif en pouces,
#'   transmises à [ggiraph::girafe()]. Ignorées si `interactif = FALSE`.
#'
#' @importFrom cli cli_abort
#' @importFrom dplyr filter select mutate
#' @importFrom ggiraph geom_point_interactive girafe opts_hover opts_hover_inv opts_tooltip opts_toolbar
#' @importFrom ggplot2 aes geom_point ggplot geom_line scale_fill_manual scale_colour_manual scale_x_continuous scale_y_continuous expansion labs theme_minimal theme margin element_blank element_text
#' @importFrom ggtext element_textbox_simple
#' @importFrom glue glue
#' @importFrom rlang is_bool is_string check_installed
#' @importFrom tidyr complete
#'
#' @return Un graphique `ggplot`. Si `interactif = FALSE`, un graphique `girafe`.
#'
#' @examples
#' \dontrun{
#' dplyr::bind_rows(
#'   oisonR:::mef_obs_oison(oison_taxon_fr_reg, "taxons", fusion_paca_corse = TRUE),
#'   oisonR:::mef_obs_oison(oison_milieux_fr_reg, "milieux", fusion_paca_corse = TRUE)
#' ) %>%
#'   oisonR::calc_obs_annuel(annee_min = 2020, annee_max = 2026) %>%
#'   plot_bilan_obs_evol(region = "Normandie", interactif = TRUE)
#' }

plot_bilan_obs_evol <- function(
    bilan_annuel,
    region,
    interactif = FALSE,
    titre = NULL,
    afficher_source = TRUE,
    largeur = 10,
    hauteur = 6
) {
  # Objets internes (non exportés) d'oisonR
  couleurs_oison <- couleurs_oison

  verifier_colonnes(
    bilan_annuel,
    c("annee", "type_obs", "nom_reg", "n")
  )
  if (!rlang::is_bool(interactif) || !rlang::is_bool(afficher_source)) {
    cli::cli_abort(
      "{.arg interactif} et {.arg afficher_source} doivent valoir {.code TRUE} ou {.code FALSE}."
    )
  }
  if (!rlang::is_string(region) || !region %in% bilan_annuel$nom_reg) {
    cli::cli_abort(c(
      "{.arg region} doit \u00eatre le nom d\'une r\u00e9gion pr\u00e9sente dans {.arg bilan_annuel}.",
      "i" = "R\u00e9gions disponibles : {.val {sort(unique(bilan_annuel$nom_reg))}}."
    ))
  }
  if (interactif) {
    rlang::check_installed(
      "ggiraph",
      reason = "pour produire un graphique interactif."
    )
  }

  # Période calculée sur l'ensemble des r\u00e9gions, pour qu'une année sans saisie
  # dans la région apparaisse bien à 0
  annee_min <- min(bilan_annuel$annee)
  annee_max <- max(bilan_annuel$annee)

  df <- bilan_annuel %>%
    dplyr::filter(.data$nom_reg == {{region}}) %>%
    dplyr::select("annee", "type_obs", "n") %>%
    tidyr::complete(
      annee = seq(annee_min, annee_max),
      type_obs = c("taxons", "milieux"),
      fill = list(n = 0)
    ) %>%
    dplyr::mutate(
      n_tot = sum(.data$n),
      n_taxons = sum(.data$n[.data$type_obs == "taxons"]),
      n_milieux = sum(.data$n[.data$type_obs == "milieux"]),
      .by = "annee"
    ) %>%
    dplyr::mutate(
      infobulle = glue::glue(
        "<b>{annee}</b><br>",
        "{n_tot} obs. au total, dont :<br>",
        "<span style=\'color:{couleurs_oison[[\'taxons\']]};font-weight:bold;\'>",
        "{n_taxons} taxons</span><br>",
        "<span style=\'color:{couleurs_oison[[\'milieux\']]};font-weight:bold;\'>",
        "{n_milieux} milieux</span>"
      )
    )

  if (is.null(titre)) {
    periode <- if (annee_min == annee_max) {
      glue::glue("sur l\'ann\u00e9e {annee_max}")
    } else {
      glue::glue("sur la p\u00e9riode {annee_min} \u00e0 {annee_max}")
    }
    titre <- glue::glue(
      "OISON - \u00c9volution du nombre d\'observations ",
      "<span style=\'color:{couleurs_oison[[\'taxons\']]};\'>taxons</span> et ",
      "<span style=\'color:{couleurs_oison[[\'milieux\']]};\'>milieux</span> ",
      "{periode} ({region})"
    )
  }

  source_donnees <- if (afficher_source) {
    paste0("Source : OFB - OISON (", format(Sys.Date(), "%d/%m/%Y"), ")")
  }

  points <- if (interactif) {
    ggiraph::geom_point_interactive(
      ggplot2::aes(tooltip = .data$infobulle, data_id = .data$annee),
      shape = 21,
      size = 2.8,
      colour = "black"
    )
  } else {
    ggplot2::geom_point(shape = 21, size = 2.8, colour = "black")
  }

  fonts_graph <- if (fonts_existe("Marianne")) "Marianne" else "sans"

  p <- ggplot2::ggplot(
    df,
    ggplot2::aes(
      x = .data$annee,
      y = .data$n,
      colour = .data$type_obs,
      fill = .data$type_obs,
      group = .data$type_obs
    )
  ) +
    ggplot2::geom_line(linewidth = 0.8) +
    points +
    ggplot2::scale_fill_manual(values = couleurs_oison) +
    ggplot2::scale_colour_manual(values = couleurs_oison) +
    ggplot2::scale_x_continuous(breaks = seq(annee_min, annee_max)) +
    ggplot2::scale_y_continuous(
      limits = c(0, NA),
      expand = ggplot2::expansion(mult = c(0.02, 0.05))
    ) +
    ggplot2::labs(
      title = titre,
      x = NULL,
      y = "Nombre d\'observations",
      caption = source_donnees
    ) +
    ggplot2::theme_minimal(base_family = fonts_graph) +
    ggplot2::theme(
      legend.position = "none",
      plot.title.position = "plot",
      plot.title = ggtext::element_textbox_simple(
        face = "bold",
        size = 15,
        margin = ggplot2::margin(t = 5, b = 10)
      ),
      plot.margin = ggplot2::margin(10, 20, 5, 5),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(size = 10),
      axis.text.x = ggplot2::element_text(size = 11),
      axis.title.y = ggplot2::element_text(size = 12)
    )

  if (!interactif) {
    return(p)
  }

  ggiraph::girafe(
    ggobj = p,
    width_svg = largeur,
    height_svg = hauteur,
    options = list(
      # transform-box + transform-origin : agrandit le point sur place, depuis
      # son centre (et non depuis l'origine du SVG)
      ggiraph::opts_hover(
        css = paste0(
          "cursor:pointer;transform-box:fill-box;transform-origin:center;",
          "transform:scale(1.4);transition:transform 0.15s ease-out;"
        )
      ),
      ggiraph::opts_hover_inv(css = "opacity:0.35;"),
      ggiraph::opts_tooltip(
        css = paste0(
          "background:#ffffff;color:#222222;padding:6px 8px;",
          "border:1px solid #cccccc;border-radius:4px;",
          "font-family:",
          fonts_graph,
          ",sans-serif;"
        )
      ),
      ggiraph::opts_toolbar(saveaspng = TRUE)
    )
  )
}
