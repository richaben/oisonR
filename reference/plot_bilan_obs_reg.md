# Graphique du nombre d'observations OISON par région

Graphique du nombre d'observations OISON par région

## Usage

``` r
plot_bilan_obs_reg(
  bilan_cumul,
  interactif = FALSE,
  titre = NULL,
  afficher_source = TRUE,
  largeur = 10,
  hauteur = 7
)
```

## Arguments

- bilan_cumul:

  dataframe issu de \[calc_obs_annuel_cum()\]

- interactif:

  Booléen. Si \`FALSE\` (défaut), renvoie un objet \`ggplot\`. Si
  \`TRUE\`, renvoie un widget \`girafe\` (nécessite le package ggiraph).

- titre:

  Titre du graphique (texte, Markdown/HTML accepté). Par défaut, un
  titre décrivant la période, avec les types d'observation en couleur.

- afficher_source:

  Booléen. Si \`TRUE\` (défaut), affiche la source « Source : OFB -
  OISON (date du jour) » en bas du graphique.

- largeur, hauteur:

  Dimensions du graphique interactif en pouces, transmises à
  \[ggiraph::girafe()\]. Ignorées si \`interactif = FALSE\`.

## Value

Un objet \`ggplot\` si \`interactif = FALSE\`, un objet \`girafe\`
(htmlwidget) sinon.

## See also

Voir \[calc_obs_annuel()\], \[calc_obs_annuel_cum()\] pour préparer les
données.

## Examples

``` r
if (FALSE) { # \dontrun{
load("C:/Users/benoit.richard/Desktop/oison_bilan_annuel_saisies/raw-data/oison_data.Rdata")
oison_df <-
dplyr::bind_rows(
oisonR:::mef_obs_oison(oison_taxon_fr_reg, "taxons", fusion_paca_corse = T),
oisonR:::mef_obs_oison(
oison_milieux_fr_reg,
"milieux",
fusion_paca_corse = T
)
) %>%
calc_obs_annuel(annee_min = 2020, annee_max = 2026) %>%
calc_obs_annuel_cum()

plot_bilan_obs_reg(oison_df, interactif = F)
} # }
```
