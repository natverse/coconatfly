# Cell type labels shared by the hemibrain and male CNS datasets

A table giving neurons of the same cell type the same label in both
datasets, for the `mapping` argument of functions such as
[`cf_cosine_plot`](https://natverse.org/coconatfly/reference/cf_cosine_plot.md)
and
[`cf_partners`](https://natverse.org/coconatfly/reference/cf_partners.md).

## Usage

``` r
hemibrain_malecns_mapping
```

## Format

A `data.frame` with one row for each of 53,369 neurons:

- dataset:

  `hemibrain` or `malecns` (factor)

- id:

  The body id (`integer64`)

- label:

  The shared label (factor)

## Source

<https://neuprint.janelia.org>

## Details

The labels were worked out by the `GraphMapper` of
[cocoa](https://github.com/flyconnectome/cocoa) 1.0.0rc3 with default
settings, using the neuPrint annotations of `hemibrain:v1.2.3` and
`male-cns:v1.0.1`. Only labels that exist in both datasets are included.
Almost all are the name of a type in at least one of the datasets. When
several types from one dataset match a single type in the other then
they all have the same label. For example the hemibrain types `AOTU018`
and `AOTU031` are both labelled `AOTU018`.

Convert `label` to character before making your own changes. See
`data-raw/hemibrain_malecns_mapping.R` in the source package for how to
update the table.

## See also

[`cf_partners`](https://natverse.org/coconatfly/reference/cf_partners.md)
for the format of mappings

## Examples

``` r
head(hemibrain_malecns_mapping)
#>     dataset        id  label
#> 1 hemibrain 200326126  CL141
#> 2 hemibrain 202916528   FS4C
#> 3 hemibrain 203253072   FS4A
#> 4 hemibrain 203253253 SMP505
#> 5 hemibrain 203257652   FS4C
#> 6 hemibrain 203594169   FS4A
# number of labels and of neurons in each dataset
nlevels(hemibrain_malecns_mapping$label)
#> [1] 4346
table(hemibrain_malecns_mapping$dataset)
#> 
#> hemibrain   malecns 
#>     19968     33401 
if (FALSE) { # \dontrun{
cf_cosine_plot(cf_ids("/type:LAL0.+", datasets=c("hemibrain", "malecns")),
  mapping=hemibrain_malecns_mapping)
} # }
```
