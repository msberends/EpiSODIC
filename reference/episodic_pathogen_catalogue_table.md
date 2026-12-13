# EpiSODIC's catalogue of pathogens beside AMR

Viruses, named after the ICTV Virus Metadata Resource and linked to NCBI
Taxonomy, and groups defined by a resistance mechanism or a pathotype
(MRSA, ESBL, STEC and the like) with the source of their definition. A
name or alias here resolves a reported pathogen name literally; see
[`episodic_pathogen_names()`](https://msberends.github.io/EpiSODIC/reference/episodic_pathogen_names.md).

## Usage

``` r
episodic_pathogen_catalogue_table(aliases = FALSE)
```

## Arguments

- aliases:

  Whether to return the aliases (one row per alias, with its language)
  rather than the pathogens.

## Value

A data frame.

## Examples

``` r
head(episodic_pathogen_catalogue_table())
#>        id                              name  kind    rank parent
#> 1 V_FLUAV                 Influenza A virus virus species   <NA>
#> 2 V_FLUBV                 Influenza B virus virus species   <NA>
#> 3 V_FLUCV                 Influenza C virus virus species   <NA>
#> 4  V_HRSV Human respiratory syncytial virus virus species   <NA>
#> 5  V_HMPV             Human metapneumovirus virus species   <NA>
#> 6  V_HPIV         Human parainfluenza virus virus   group   <NA>
#>                                                                        definition
#> 1                                                                            <NA>
#> 2                                                                            <NA>
#> 3                                                                            <NA>
#> 4                                                                            <NA>
#> 5                                                                            <NA>
#> 6 Human parainfluenza virus of any type (1 to 4), where the type is not reported.
#>   ictv_genus                   ictv_species      ictv_id
#> 1       <NA> Alphainfluenzavirus influenzae ICTV19710226
#> 2       <NA>  Betainfluenzavirus influenzae ICTV19710224
#> 3       <NA> Gammainfluenzavirus influenzae ICTV19870699
#> 4       <NA>       Orthopneumovirus hominis ICTV19750170
#> 5       <NA>        Metapneumovirus hominis ICTV20073072
#> 6       <NA>                           <NA>         <NA>
#>                     ictv_virus_name ictv_abbreviation
#> 1                 influenza A virus             FLUAV
#> 2                 influenza B virus             FLUBV
#> 3                 influenza C virus             FLUCV
#> 4 human respiratory syncytial virus              HRSV
#> 5             human metapneumovirus              HMPV
#> 6                              <NA>              <NA>
#>                          taxonomy_source ncbi_taxid
#> 1 ICTV VMR MSL41 (VMR_MSL41.v1.20260729)    2955291
#> 2 ICTV VMR MSL41 (VMR_MSL41.v1.20260729)    2955465
#> 3 ICTV VMR MSL41 (VMR_MSL41.v1.20260729)    2955935
#> 4 ICTV VMR MSL41 (VMR_MSL41.v1.20260729)    3049954
#> 5 ICTV VMR MSL41 (VMR_MSL41.v1.20260729)    3048148
#> 6                                   <NA>       <NA>
#>                       ncbi_query source
#> 1 Alphainfluenzavirus influenzae   <NA>
#> 2  Betainfluenzavirus influenzae   <NA>
#> 3 Gammainfluenzavirus influenzae   <NA>
#> 4       Orthopneumovirus hominis   <NA>
#> 5        Metapneumovirus hominis   <NA>
#> 6                           <NA>   <NA>
```
