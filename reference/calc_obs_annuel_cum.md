# Cumuler les observations OISON sur la période

Additionne les effectifs annuels par type d'observation et par région,
et calcule le total des deux types (taxons + milieux) pour chaque
région.

## Usage

``` r
calc_obs_annuel_cum(df_obs)
```

## Arguments

- df_obs:

  Tableau issu de \[calc_obs_annuel()\].

## Value

Un dataframe au format tibble avec les colonnes \`type_obs\`,
\`code_insee_de_la_region\`, \`nom_reg\`, \`n\` (observations du type
sur la période), \`n_tot\` (total taxons + milieux de la région),
\`annee_min\` et \`annee_max\` (années présentes dans les données), trié
par \`n_tot\` décroissant.

## See also

\[plot_bilan_oison_reg()\] pour représenter ce bilan.

## Examples

``` r
if (FALSE) { # \dontrun{
bilan_obs_annuel <- calc_obs_annuel(df_obs, annee_min = 2020, annee_max = 2025)
bilan_cumul <- calc_obs_annuel_cum(bilan_annuel)
} # }
```
