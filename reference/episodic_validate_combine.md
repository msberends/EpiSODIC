# Combine Validation Results Measured Over Different Seeds

A validation study is a set of independent replicates, one per seed, and
nothing requires them to be measured in one call. Replicates of the same
design can be measured separately, on different processes or different
machines, and combined here into the result one call over all their
seeds would have returned: the per-seed tables are bound together, and
the time-to-detection curve and the summary are recomputed from them
rather than averaged, because a pooled proportion is not the mean of
per-seed ones.

## Usage

``` r
episodic_validate_combine(...)
```

## Arguments

- ...:

  `episodic_validation` objects, from
  [`episodic_validate_detection()`](https://msberends.github.io/EpiSODIC/reference/episodic_validate_detection.md)
  or
  [`episodic_validate_comparator()`](https://msberends.github.io/EpiSODIC/reference/episodic_validate_comparator.md),
  or a single list of them.

## Value

An `episodic_validation` object over all their seeds, with rows in the
order the results were given, and `meta$generated_at` the latest of
theirs.

## Details

Only results of one design combine. Everything in `meta` other than the
seeds, the stream-weeks they add up to and the time they were generated
must be identical: the package version, the configuration hash, the run
dates, the thresholds, the generator's settings and, for a comparator,
its method and parameters. A result that differs in any of these is a
different study, and combining it is an error. So is a seed that occurs
in more than one result, which would count one realisation twice.

Results previously re-matched by
[`episodic_validate_rethreshold()`](https://msberends.github.io/EpiSODIC/reference/episodic_validate_rethreshold.md)
combine only with results re-matched from the same thresholds.

## See also

[`episodic_validate_detection()`](https://msberends.github.io/EpiSODIC/reference/episodic_validate_detection.md)

## Examples

``` r
# \donttest{
one <- episodic_validate_detection(seeds = 1)
two <- episodic_validate_detection(seeds = 2)
both <- episodic_validate_combine(one, two)
both$meta$seeds
#> [1] 1 2
# }
```
