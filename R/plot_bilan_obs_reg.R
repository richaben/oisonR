#' Graphique du nombre d'observations OISON par région
#'
#' @param bilan_cumul dataframe issu de [calc_obs_annuel_cum()]
#' @param interactif Booléen. Si `FALSE` (défaut), renvoie un objet `ggplot`.
#'   Si `TRUE`, renvoie un widget `girafe` (nécessite le package
#'   \pkg{ggiraph}).
#' @param titre Titre du graphique (texte, Markdown/HTML accepté). Par
#'   défaut, un titre décrivant la période, avec les types d'observation en
#'   couleur.
#' @param afficher_source Booléen. Si `TRUE` (défaut), affiche la source
#'   « Source : OFB - OISON (date du jour) » en bas du graphique.
#' @param largeur,hauteur Dimensions du graphique interactif en pouces,
#'   transmises à [ggiraph::girafe()]. Ignorées si `interactif = FALSE`.
#'
#' @return Un objet `ggplot` si `interactif = FALSE`, un objet `girafe`
#'   (htmlwidget) sinon.
#'
#' @importFrom cli cli_abort
#' @importFrom dplyr mutate
#' @importFrom ggiraph geom_col_interactive girafe opts_hover opts_hover_inv opts_tooltip opts_toolbar
#' @importFrom ggplot2 aes geom_col ggplot scale_fill_manual scale_x_continuous expansion labs theme_minimal theme margin element_blank element_text
#' @importFrom ggtext element_textbox_simple
#' @importFrom glue glue
#' @importFrom rlang is_bool check_installed
#' @importFrom stats reorder
#' @importFrom stringr str_wrap
#'
#' @seealso Voir [calc_obs_annuel()],
#'   [calc_obs_annuel_cum()] pour préparer les données.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' load("C:/Users/benoit.richard/Desktop/oison_bilan_annuel_saisies/raw-data/oison_data.Rdata")
#' oison_df <-
#' dplyr::bind_rows(
#' oisonR:::mef_obs_oison(oison_taxon_fr_reg, "taxons", fusion_paca_corse = T),
#' oisonR:::mef_obs_oison(
#' oison_milieux_fr_reg,
#' "milieux",
#' fusion_paca_corse = T
#' )
#' ) %>%
#' calc_obs_annuel(annee_min = 2020, annee_max = 2026) %>%
#' calc_obs_annuel_cum()
#'
#' plot_bilan_obs_reg(oison_df, interactif = F)
#' }

plot_bilan_obs_reg <- function(
    bilan_cumul,
    interactif = FALSE,
    titre = NULL,
    afficher_source = TRUE,
    largeur = 10,
    hauteur = 7
) {
  # Vérifications --------------------------------------------------------------
  verifier_colonnes(
    bilan_cumul,
    c(
      "type_obs",
      "code_insee_de_la_region",
      "nom_reg",
      "n",
      "n_tot",
      "annee_min",
      "annee_max"
    )
  )
  if (!rlang::is_bool(interactif) || !rlang::is_bool(afficher_source)) {
    cli::cli_abort(
      "{.arg interactif} et {.arg afficher_source} doivent valoir {.code TRUE} ou {.code FALSE}."
    )
  }
  if (interactif) {
    rlang::check_installed(
      "ggiraph",
      reason = "pour produire un graphique interactif."
    )
  }

  # Données --------------------------------------------------------------------
  df <-
    bilan_cumul %>%
    dplyr::mutate(
      n_taxons = sum(.data$n[.data$type_obs == "taxons"]),
      n_milieux = sum(.data$n[.data$type_obs == "milieux"]),
      .by = "code_insee_de_la_region"
    ) %>%
    dplyr::mutate(
      region = stats::reorder(
        stringr::str_wrap(.data$nom_reg, 10),
        .data$n_tot
      ),
      infobulle = glue::glue(
        "<b>{nom_reg}</b><br>",
        "{n_tot} obs. au total, dont :<br>",
        "<span style='color:{couleurs_oison[['taxons']]};font-weight:bold;'>",
        "{n_taxons} taxons</span><br>",
        "<span style='color:{couleurs_oison[['milieux']]};font-weight:bold;'>",
        "{n_milieux} milieux</span>"
      )
    )

  if (is.null(titre)) {
    titre <- glue::glue(
      "OISON - Nombre d'observations ",
      "<span style='color:{couleurs_oison[['taxons']]};'>taxons</span> et ",
      "<span style='color:{couleurs_oison[['milieux']]};'>milieux</span> ",
      "par r\u00e9gion sur la p\u00e9riode {min(df$annee_min)} \u00e0 {max(df$annee_max)}"
    )
  }

  if ((min(df$annee_min) == max(df$annee_max))) {
    titre <- glue::glue(
      "OISON - Nombre d'observations ",
      "<span style='color:{couleurs_oison[['taxons']]};'>taxons</span> et ",
      "<span style='color:{couleurs_oison[['milieux']]};'>milieux</span> ",
      "par r\u00e9gion sur l'ann\u00e9e {max(df$annee_max)}"
    )
  }

  source_donnees <- if (afficher_source) {
    paste0("Source : OFB - OISON (", format(Sys.Date(), "%d/%m/%Y"), ")")
  }

  # Barres : interactives (ggiraph) ou statiques --------------------------------
  barres <- if (interactif) {
    ggiraph::geom_col_interactive(
      ggplot2::aes(
        tooltip = .data$infobulle,
        data_id = .data$code_insee_de_la_region
      ),
      colour = "black",
      linewidth = 0.2
    )
  } else {
    ggplot2::geom_col(colour = "black", linewidth = 0.2)
  }


  fonts_graph <-
    if (fonts_existe("Marianne")) "Marianne" else "sans"

  # Graphique ------------------------------------------------------------------
  p <-
    ggplot2::ggplot(
      df,
      ggplot2::aes(x = .data$n, y = .data$region, fill = .data$type_obs)
    ) +
    barres +
    ggplot2::scale_fill_manual(values = couleurs_oison) +
    ggplot2::scale_x_continuous(
      expand = ggplot2::expansion(mult = c(0, 0.05))
    ) +
    ggplot2::labs(
      title = titre,
      x = "Nombre d'observations",
      y = NULL,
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
      panel.grid.major.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(size = 10),
      axis.text.x = ggplot2::element_text(size = 11),
      axis.title.x = ggplot2::element_text(size = 12)
    )

  if (!interactif) {
    return(p)
  }

  ggiraph::girafe(
    ggobj = p,
    width_svg = largeur,
    height_svg = hauteur,
    options = list(
      ggiraph::opts_hover(css = "stroke-width:1.5px;"),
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
