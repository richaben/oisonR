# Graphique de l'évolution annuelle du nombre d'observations OISON pour une région

Evolution des observations (taxons, milieux) au cours du temps pour la
région choisie.

## Usage

``` r
plot_bilan_obs_evol(
  bilan_annuel,
  region,
  interactif = FALSE,
  titre = NULL,
  afficher_source = TRUE,
  largeur = 10,
  hauteur = 6
)
```

## Arguments

- bilan_annuel:

  dataframe issu de \[oisonR::calc_obs_annuel()\]

- region:

  Nom de la région, tel qu'il figure dans la colonne \`nom_reg\`.

- interactif:

  Booléen. Si \`FALSE\` (défaut), renvoie un objet \`ggplot\`. Si
  \`TRUE\`, renvoie un widget \`girafe\` (nécessite le package
  'ggiraph').

- titre:

  Titre du graphique. Par défaut, un titre décrivant la région et la
  période, avec les types d'observation en couleur.

- afficher_source:

  Booléen. Si \`TRUE\` (défaut), affiche la source « Source : OFB -
  OISON (date du jour) » en bas du graphique.

- largeur, hauteur:

  Dimensions du graphique interactif en pouces, transmises à
  \[ggiraph::girafe()\]. Ignorées si \`interactif = FALSE\`.

## Value

Un graphique \`ggplot\`. Si \`interactif = FALSE\`, un graphique
\`girafe\`.

## Examples

``` r
if (FALSE) { # \dontrun{
dplyr::bind_rows(
  oisonR:::mef_obs_oison(oison_taxon_fr_reg, "taxons", fusion_paca_corse = TRUE),
  oisonR:::mef_obs_oison(oison_milieux_fr_reg, "milieux", fusion_paca_corse = TRUE)
) %>%
  oisonR::calc_obs_annuel(annee_min = 2020, annee_max = 2026) %>%
  plot_bilan_obs_evol(region = "Normandie", interactif = TRUE)
} # }
```
