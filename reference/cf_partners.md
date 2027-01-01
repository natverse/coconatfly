# Flexible function for fetching partner data across datasets

Flexible function for fetching partner data across datasets

## Usage

``` r
cf_partners(
  ids,
  threshold = 1L,
  partners = c("inputs", "outputs"),
  bind.rows = TRUE,
  MoreArgs = list(),
  keep.all = FALSE,
  use_superclass = getOption("coconatfly.use_superclass", FALSE),
  harmonise_class = getOption("coconatfly.harmonise_class", FALSE),
  mapping = NULL
)
```

## Arguments

- ids:

  A list of ids named by the relevant datasets (see examples) or any
  other input that can be processed by the
  [`keys`](https://natverse.org/coconatfly/reference/keys.md) function
  (including a `hclust` dendrogram object.)

- threshold:

  return only edges with at least this many matches. 0 is an option
  since neuprint sometimes returns 0 weight edges.

- partners:

  Whether to return inputs or outputs

- bind.rows:

  Whether to bind data.frames for each dataset together, keeping only
  the common columns (default `TRUE` for convenience but note that some
  columns will be dropped by unless `keep.all=TRUE`).

- MoreArgs:

  Additional arguments in the form of a hierarchical list (expert use;
  see details and examples).

- keep.all:

  Whether to keep all columns when processing multiple datasets rather
  than just those in common (default=`FALSE` only keeps shared columns).

- use_superclass:

  If `TRUE`, rename class/subclass/subsubclass columns to
  superclass/class/subclass. Can also be set via the
  `coconatfly.use_superclass` option.

- harmonise_class:

  If `TRUE`, harmonise class values to malecns style across all
  datasets. Can also be set via the `coconatfly.harmonise_class` option.

- mapping:

  Optional cell type labels shared across datasets. Either a
  `data.frame` with columns `dataset`, `id` and `label` or the path to a
  parquet, arrow, feather or csv file containing one, such as the
  `mapping.parquet` of a saved cocoa project. See details.

## Value

A data.frame or a named list (when `bind.rows=FALSE`). When `mapping` is
supplied there is an additional column `shared_label` for the partner
neurons, which is `NA` for those without a label.

## Details

fancr and fafbseg functions have usually used a `>` relationship for the
threshold, but here (as of May 2024) it is uniformly a `>=`
relationship.

`MoreArgs` is structured as a list with a top layer naming datasets
(using the same long names as
[`cf_datasets`](https://natverse.org/coconatfly/reference/cf_datasets.md).
The second (lower) layer names the arguments that will be passed to
dataset-specific functions such as
[`fafbseg::flywire_partner_summary2`](https://rdrr.io/pkg/fafbseg/man/flywire_partner_summary2.html)
and
[`malevnc::manc_connection_table`](https://natverse.org/malevnc/reference/manc_connection_table.html).

`mapping` assigns neurons to cell types that are shared across datasets,
e.g. as worked out by the
[cocoa](https://github.com/flyconnectome/cocoa) Python package. It has
one row for each neuron with columns `dataset`, `id` and `label`. Any
other columns, rows without a label and datasets unknown to coconatfly
are ignored. If a neuron has more than one label then the first is used.
Ids must come from the same version of each dataset as the connectivity
data; you will get a warning when none of the partners in a dataset has
a label.
[`hemibrain_malecns_mapping`](https://natverse.org/coconatfly/reference/hemibrain_malecns_mapping.md)
is an example for the hemibrain and male CNS.

## Examples
