# Multi dataset cosine clustering

`cf_cosine_plot` is the workhorse function for within and across dataset
connectivity clustering. You can pass it the (processed) output of
`multi_connection_table` if you need more control. See examples.

`multi_connection_table` fetches partner connectivity data (the first
step in `cf_cosine_plot`) but then gives you the option e.g. to select
specific classes of partner neurons, fix type names etc. See examples.

## Usage

``` r
cf_cosine_plot(
  ids = NULL,
  ...,
  threshold = 5,
  partners = c("outputs", "inputs"),
  nhops = 0L,
  min_frac = 0.005,
  remove_query = FALSE,
  labRow = "{type}_{coconatfly::abbreviate_datasets(dataset)}{side}",
  group = if (is.null(mapping)) "type" else "shared_label",
  heatmap = TRUE,
  matrix = FALSE,
  interactive = FALSE,
  drop_dataset_prefix = FALSE,
  keep.all.meta = TRUE,
  min_datasets = Inf,
  mapping = NULL,
  nas = c("zero", "drop"),
  method = c("ward.D", "single", "complete", "average", "mcquitty", "median", "centroid",
    "ward.D2")
)

multi_connection_table(
  ids,
  partners = c("inputs", "outputs"),
  threshold = 1L,
  group = if (is.null(mapping)) "type" else "shared_label",
  nhops = 0L,
  min_frac = 0.005,
  drop_query_partners = FALSE,
  check_missing = TRUE,
  min_datasets = Inf,
  prefer.foreign = NA,
  keep.all = FALSE,
  MoreArgs = NULL,
  mapping = NULL,
  ...
)
```

## Arguments

- ids:

  A set of across dataset
  [`keys`](https://natverse.org/coconatfly/reference/keys.md) *or*
  neuron ids wrapped by
  [`cf_ids`](https://natverse.org/coconatfly/reference/cf_ids.md) *or* a
  dataframe compatible with the
  [`keys`](https://natverse.org/coconatfly/reference/keys.md) function.

- ...:

  additional arguments passed to
  [`cf_partners`](https://natverse.org/coconatfly/reference/cf_partners.md)

- threshold:

  return only edges with at least this many matches. 0 is an option
  since neuprint sometimes returns 0 weight edges.

- partners:

  Whether to return inputs or outputs

- nhops:

  Number of intermediate interneuron layers to traverse when computing
  effective connectivity. `0` (the default) uses direct partners; `1` is
  the “one-hop” (2nd-order) case, etc. See **details**.

- min_frac:

  Per-type fractional threshold (default `0.005`) used when `nhops>0` to
  prune each layer (including the final one) to partner types receiving
  at least this fraction of effective input. A scalar or a vector with
  one value per hop. Becomes a per-neuron cut when `group=FALSE` (see
  **details**). Ignored when `nhops=0`.

- remove_query:

  Whether to exclude the query neurons from the partners at every hop,
  both as intermediate interneurons and as final targets (default
  `FALSE`). Only relevant when `nhops>0`.

- labRow:

  Optionally, either string that can be interpolated by
  [`glue`](https://glue.tidyverse.org/reference/glue.html) *or* a
  character vector matching the number of neurons specified by `ids`.
  See **details** for an important limitation in the second case.

- group:

  The name or the grouping column for partner connectivity (defaults to
  `"type"`, or `"shared_label"` with a `mapping`) or a logical where
  `group=FALSE` means no grouping (see details).

- heatmap:

  A logical indicating whether or not to plot the heatmap *OR* a
  function to plot the heatmap whose argument names are compatible with
  `stats::`[`heatmap`](https://rdrr.io/r/stats/heatmap.html).
  `gplots::heatmap.2` is a good example. Defaults to `TRUE` therefore
  plotting the full heatmap with
  `stats::`[`heatmap`](https://rdrr.io/r/stats/heatmap.html).

- matrix:

  Whether to return the raw cosine matrix (rather than a
  heatmap/dendrogram)

- interactive:

  Whether to plot an interactive heatmap (allowing zooming and id
  selection). See details.

- drop_dataset_prefix:

  Whether to remove dataset prefix such as `hb:` or `fw:` from
  dendrograms. This is useful when reviewing neurons in interactive
  mode.

- keep.all.meta:

  Whether to keep all meta data information for the query neurons to
  allow for more flexible labelling of the dendrogram (default `TRUE`
  for convenience, so not really clear why you would want to set to
  `FALSE`). See the `keep.all` argument of
  [`cf_meta`](https://natverse.org/coconatfly/reference/cf_meta.md) for
  details.

- min_datasets:

  How many datasets a type must be in to be included in the output. The
  default of `Inf` =\> all datasets must contain the cell type. A
  negative number defines the number of datasets from which a type can
  be missing. For example `-1` would mean that types would still be
  included even if they are missing from one dataset. See details for
  how datasets are counted with a `mapping`.

- mapping:

  Optional cell type labels shared across datasets. Either a
  `data.frame` with columns `dataset`, `id` and `label` or the path to a
  parquet, arrow, feather or csv file containing one, such as the
  `mapping.parquet` of a saved cocoa project. See details.

- nas:

  What to do with entries that have NAs. Default is to set them to 0
  similarity.

- method:

  The cluster method to use (see
  [`hclust`](https://rdrr.io/r/stats/hclust.html))

- drop_query_partners:

  Whether to drop partners that are themselves query neurons, leaving
  only connections with other neurons (default `FALSE`). Other neurons
  of the same type are kept. When `nhops>0` query neurons are dropped at
  every hop.

- check_missing:

  Whether to report if any query neurons are dropped (due to
  insufficient partner neurons) (default:`TRUE`).

- prefer.foreign:

  Whether to use foreign types for male CNS data. The default value of
  `NA` prefers foreign types when multiple datasets including malecns
  are requested. See details.

- keep.all:

  Whether to keep all columns when processing multiple datasets rather
  than just those in common (default=`FALSE` only keeps shared columns).

- MoreArgs:

  Passed to
  [`cf_partners`](https://natverse.org/coconatfly/reference/cf_partners.md)
  For expert use only.

## Value

The result of [`heatmap`](https://rdrr.io/r/stats/heatmap.html)
invisibly including the row and column dendrograms *or* when
`heatmap=FALSE`, an [`hclust`](https://rdrr.io/r/stats/hclust.html)
dendrogram *or* when `maxtrix=TRUE` a cosine matrix.

`multi_connection_table` returns a connectivity dataframe as returned by
`cf_partners` but with an additional column `partners` which indicates
(for each row) whether the partner neurons are the input or output
neurons.

## Details

`group=FALSE` only makes sense for single dataset clustering - type
labels are essential for linking connectivity across datasets. However
`group=FALSE` can be useful e.g. for co-clustering columnar elements in
the visual system that have closely related partners usually because
they are in neighbouring columns. At the time of writing, there is no
metadata support in FANC so `group=FALSE` is the only option there.

`group` can be set to other metadata columns such as `class` or
`hemilineage`, `serial` (serially homologous cell group) if available.
This can reveal other interesting features of organisation.

**Shared labels**. Cell types often have different names in different
datasets, or are split in one and merged in another. If you supply a
`mapping` (see
[`cf_partners`](https://natverse.org/coconatfly/reference/cf_partners.md)
for the format) then partners are grouped by the resulting
`shared_label` column rather than by `type`, and partners without a
label are dropped. `min_datasets` then counts the datasets in which any
neuron has the label according to `mapping`, rather than those where it
was found amongst the partners. Types that are partners in only one
dataset therefore count as a difference between the query neurons
instead of being left out.

Tables made by `multi_connection_table` with a `mapping` are also
grouped by `shared_label`, so that is the column to edit if you want to
adjust the types before plotting. If you chose another `group` for
`multi_connection_table` then you must also pass it to `cf_cosine_plot`.

**Multihop (effective) connectivity**. By default (`nhops=0`) neurons
are clustered by their direct partners. Setting `nhops>0` instead
clusters them by their *effective* connectivity onto partners reached
through one or more intermediate interneuron layers, following the
method of Schlegel et al. (2021). At each step the connectivity is
input-normalised (so the inputs to every postsynaptic cell sum to 1) and
the successive matrices are multiplied, computed separately within each
dataset. `nhops=1` corresponds to their “one-hop” (2nd-order) pathways,
`nhops=2` to 3rd-order and so on. Because the intermediate partner sets
grow quickly, `min_frac` prunes each layer to types that receive at
least that fraction of effective input (per-type, applied at every hop
including the final one); it defaults to a small non-zero value when
`nhops>0`.

Partner neurons lacking a group label (e.g. an untyped neuron when
`group="type"`) are handled differently depending on where they sit. In
an *intermediate* layer they form their own singleton groups and are
thresholded per neuron, so connectivity still propagates through a
poorly typed layer to well typed neurons beyond it - which is often the
whole point of looking more than one hop away. In the *final* layer they
are dropped, since an untyped neuron cannot serve as a shared feature;
this matches the behaviour for direct partners when `nhops=0`.

`group=FALSE` works for multihop too: each neuron is then treated as its
own group, so the features are individual n-th order partner neurons and
`min_frac` becomes a per-neuron rather than a per-type cut. This is the
only option for datasets without metadata (e.g. FANC) and is useful for
columnar neurons, but as for `nhops=0` it only really makes sense within
a single dataset, since individual neurons do not correspond across
datasets. Note that per-neuron effective weights are smaller than their
per-type aggregates, so you may want a smaller `min_frac` than the
default.

The `labRow` argument is most conveniently specified as a length 1
string to be interpolated by
[`glue`](https://glue.tidyverse.org/reference/glue.html); this will
happen in the context of a data frame generated by
[`cf_meta`](https://natverse.org/coconatfly/reference/cf_meta.md). One
reason why this is convenient is that you do not have to think about
matching up the labels to the order of neurons in the dendrogram

However, if you need to use additional information for your labels not
present in the
[`cf_meta`](https://natverse.org/coconatfly/reference/cf_meta.md) data
then you will need to generate your own `labRow` vector. The recommended
way to do this is to use
[`cf_meta`](https://natverse.org/coconatfly/reference/cf_meta.md) to
fetch the metadata for your neurons and then to construct an additional
column with your preferred label. This ensures that each entry in the
`labRow` argument can be matched to a specific neuron (defined by the
`key` column of the metadata data frame).

Note that if you try to pass a user defined `labRow` character vector
without supplying an explicitly ordered set of neurons to the `ids`
argument then you will get an error. This is because `cf_cosine_plot`
has no way of knowing which label corresponds to which neuron, almost
certainly resulting in incorrect row labels on your dendrogram.

At present the malecns dataset is the best integrated of all with
"foreign type" columns referencing the prior flywire female brain and
MANC male nerve cord datasets. These in turn have been the target of
ongoing FANC and BANC annotation efforts. Therefore right now the
simplest way to ensure that types can be matched across datasets is to
use `prefer.foreign=TRUE` when requesting multiple datasets. However
when using just the malecns, the standard typing for that dataset has
some improvements, so `prefer.foreign=FALSE` would be better. The
default setting of `prefer.foreign=NA` therefore chooses
`prefer.foreign=TRUE` when malecns and at least one other dataset are
being requested and `FALSE` otherwise. It also chooses `FALSE` when
grouping by the shared labels of a `mapping`, since types are then not
used for matching.

Nevertheless, if you want really tight control of the type to type
mapping it is recommended to fetch with
`prefer.foreign=F, min_datasets=1` and then manually review and fix up
any types that you know should match. If you also set `keep.all=T` they
you can access the foreign types columns as part of your logic for doing
this.

## Examples

``` r
# \donttest{
# basic cosine clustering, in this case for one dataset
cf_cosine_plot(cf_ids(hemibrain="/type:LAL00.+"))


# same but dropping the dataset prefix in the column labels
cf_cosine_plot(cf_ids(hemibrain="/type:LAL00.+"),
  drop_dataset_prefix = TRUE)


# only cluster by inputs
cf_cosine_plot(cf_ids(hemibrain="/type:LAL00.+"), partners='in')


# or outputs
cf_cosine_plot(cf_ids(hemibrain="/type:LAL00.+"), partners='out')


# the same but without grouping partner connectivity by type
# only makes sense for single dataset plots
cf_cosine_plot(cf_ids(hemibrain="/type:LAL00.+"), group = FALSE)


## Using user supplied row labels
# e.g. because you have some labels of your own that you want to add
library(dplyr)
#> 
#> Attaching package: ‘dplyr’
#> The following objects are masked from ‘package:nat’:
#> 
#>     intersect, setdiff, union
#> The following objects are masked from ‘package:stats’:
#> 
#>     filter, lag
#> The following objects are masked from ‘package:base’:
#> 
#>     intersect, setdiff, setequal, union
library(glue)
lalmeta=cf_meta(cf_ids(hemibrain="/type:LAL00.+"))
# NB left_join requires the id columns to have the same character data type
mytypes=data.frame(
  id=as.character(c(5813047453, 1011611587)),
  mytype=c("alice", 'bob'))
# NB glue::glue functions makes the label using column names
lalmeta2=left_join(lalmeta, mytypes, by='id') %>%
  mutate(label=glue('{type}_{side} :: {mytype}'))
head(lalmeta2)
#>           id pre post upstream downstream status    statusLabel     voxels
#> 1 5813047453 943 2867     2867       7967 Traced Roughly traced 1709019324
#> 2 1011611587 876 2392     2392       8542 Traced Roughly traced 1502700413
#> 3 5813041304 288  905      905       2089 Traced Roughly traced  695312778
#> 4  894362173 208  469      469       1703 Traced Roughly traced  469303915
#> 5 1572520204 126  474      474        863 Traced Roughly traced  402431356
#> 6 5901201676 120  383      383        832 Traced Roughly traced  360821541
#>   cropped instance   type lineage notes soma side class subclass subsubclass
#> 1   FALSE LAL001_R LAL001   ADL02  <NA> TRUE    R  <NA>     <NA>        <NA>
#> 2   FALSE LAL002_R LAL002   ADL02  <NA> TRUE    R  <NA>     <NA>        <NA>
#> 3   FALSE LAL003_R LAL003   ADL06  <NA> TRUE    R  <NA>     <NA>        <NA>
#> 4   FALSE LAL004_R LAL004   ADL06  <NA> TRUE    R  <NA>     <NA>        <NA>
#> 5   FALSE LAL005_R LAL005   ADL06  <NA> TRUE    R  <NA>     <NA>        <NA>
#> 6   FALSE LAL005_R LAL005   ADL06  <NA> TRUE    R  <NA>     <NA>        <NA>
#>   group tissue sex   dataset           key mytype             label
#> 1  <NA>  brain   F hemibrain hb:5813047453  alice LAL001_R :: alice
#> 2  <NA>  brain   F hemibrain hb:1011611587    bob   LAL002_R :: bob
#> 3  <NA>  brain   F hemibrain hb:5813041304   <NA>    LAL003_R :: NA
#> 4  <NA>  brain   F hemibrain  hb:894362173   <NA>    LAL004_R :: NA
#> 5  <NA>  brain   F hemibrain hb:1572520204   <NA>    LAL005_R :: NA
#> 6  <NA>  brain   F hemibrain hb:5901201676   <NA>    LAL005_R :: NA

# now use that in the plot
# NB with function allows cf_cosine_plot to use dataframe columns directly
lalmeta2 %>%
 with(cf_cosine_plot(key, labRow=label))


# bigger clustering
lalhc=cf_cosine_plot(cf_ids(hemibrain="/type:LAL.+"), heatmap=FALSE)
#> Warning: diag(V) has non-positive or non-finite entries; finite result is doubtful
lalmeta=cf_meta(lalhc)
lalmeta=coconat::add_cluster_info(lalmeta, lalhc, h=0.75, idcol='key')

# }
if (FALSE) { # \dontrun{
## The previous examples are for single datasets to avoid authentication issues
## on the build server, but similar queries could be run for multiple datasets
cf_cosine_plot(cf_ids(flywire="/type:LAL.+", malecns="/type:LAL.+"))

# we can use a range of dataset-specific columns to decorate labels
cf_cosine_plot(cf_ids(flywire="/type:LAL0.+", hemibrain="/type:LAL0.+"),
  labRow = "{top_nt}")

cf_cosine_plot(cf_ids("/type:LAL.+", datasets='brain'))
# same as since the default is brain
cf_cosine_plot(cf_ids("/type:LAL.+"))

# just make the hclust dendrogram
lalhc=cf_cosine_plot(cf_ids("/type:LAL.+"), heatmap=FALSE)
lalmeta=cf_meta(lalhc)
lalmeta=coconat::add_cluster_info(lalmeta, lalhc, h=0.75)

# plot results in a big dendrogram
pdf("lalhc.pdf", width = 150,height = 20, family = 'Courier')
plot(lalhc, labels=glue::glue_data("{type}_{abbreviate_datasets(dataset)}{side}",
 .x=lalmeta), hang = -.01, cex=.7)
dev.off()

# look at the results interactively
cf_cosine_plot(cf_ids("/type:LAL.+"), interactive=TRUE)

# match partners using cell type labels shared across datasets
cf_cosine_plot(cf_ids("/type:LAL.+", datasets=c("hemibrain", "malecns")),
  mapping=hemibrain_malecns_mapping)
# the same with labels from a saved cocoa project
cf_cosine_plot(cf_ids("/type:LAL.+", datasets=c("hemibrain", "malecns")),
  mapping="myproject/mapping.parquet")
} # }

# \donttest{
# Showcase examples using multi_connection_table to allow
# only a subset of partners to be used for typing
mct=multi_connection_table(cf_ids(hemibrain="/lLN2.+"), partners='in')
cf_cosine_plot(mct)

library(dplyr)
mct2=mct %>% filter(!grepl("PN",type))
cf_cosine_plot(mct2)


mct3=cf_ids("/type:lLN2.+", datasets=c("hemibrain", "flywire")) %>%
  multi_connection_table(., partners='in') %>%
  mutate(class=case_when(
   grepl("LN", type) ~ "LN",
   grepl("RN", type) ~ "RN",
   grepl("^M.*PN", type) ~ 'mPN',
   grepl("PN", type) ~ 'uPN',
   TRUE ~ 'other'
  )) %>%
  # try merging connectivity for partners that don't have much specificity
  mutate(type=case_when(
  class=="RN" ~ sub("_.+", "", type),
  class=="uPN" ~ 'uPN',
  TRUE ~ type
  ))
#> Loading required namespace: git2r
#> Matching types across datasets. Keeping 109639/137338 input connections with total weight 631127/868364 (73%)
if (FALSE) { # \dontrun{
mct3%>%
  # remove RN/uPN connectivity could also use the merged connectivity
  filter(!class %in% c("RN", "uPN")) %>%
  cf_cosine_plot(interactive=TRUE)
} # }

# This time focus in on a small number of query neurons
mct3 %>%
  mutate(query_key=ifelse(partners=='outputs', pre_key, post_key)) %>%
  filter(query_key %in% cf_ids('/type:lLN2(T_[bde]|X08)',
    datasets = c("hemibrain", "flywire"), keys = TRUE)) %>%
  cf_cosine_plot()

# }

# another worked example lLN1 neurons
# \donttest{
lLN1=cf_ids("/type:lLN1_.+", datasets=c("hemibrain", "flywire")) %>%
  multi_connection_table(., partners='in') %>%
  mutate(class=case_when(
   grepl("LN", type) ~ "LN",
   grepl("RN", type) ~ "RN",
   grepl("^M.*PN", type) ~ 'mPN',
   grepl("PN", type) ~ 'uPN',
   TRUE ~ 'other'
  )) %>%
  mutate(type=case_when(
  class=="RN" ~ sub("_.+", "", type),
  class=="uPN" ~ 'uPN',
  TRUE ~ type
  ))
#> Matching types across datasets. Keeping 12842/20029 input connections with total weight 113028/237205 (48%)

lLN1 %>%
  filter(!class %in% c("RN", "uPN")) %>%
  cf_cosine_plot()

# }
```
