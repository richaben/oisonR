# Compter les observations OISON par année, régions et types d'observations

Compte le nombre d'observations distinctes (\`observation_id\`) par
année, type d'observation et région, sur une période donnée.

## Usage

``` r
calc_obs_annuel(df_obs, annee_min, annee_max)
```

## Arguments

- df_obs:

  tableau des observations OISON (taxons, milieux).

- annee_min, annee_max:

  Années (entiers) de début et de fin de la période, incluses.

## Value

Un dataframe au format tibble avec les colonnes \`annee\`, \`type_obs\`,
\`code_insee_de_la_region\`, \`nom_reg\` et \`n\` (nombre
d'observations), \`n_tot\` (nombre total d'observation)

## Examples

``` r
if (FALSE) { # \dontrun{
bilan_obs_annuel <- calc_obs_annuel(df_obs, annee_min = 2020, annee_max = 2025)
} # }
```
