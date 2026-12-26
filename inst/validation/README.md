# External validation at a site

The guideline is [`vignette("external-validation")`](https://msberends.github.io/EpiSODIC/articles/external-validation.html). This folder holds what it uses:

- `pathogens.csv`: the pathogens of the study, the same at every site
- `site.R`: prepare the data, replay the weekly runs, assess, and file the results
- `analysis.R`: read the results of all sites and analyse them

These are scripts and not functions of the package, so that `R/` stays what the validation study on generated outbreaks measured. `data-raw/external_validation/rehearsal.R` in the repository takes two made-up sites through all of it and checks the outcome against the known answer.
