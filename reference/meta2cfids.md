# Convert a metadata table from any source into coconatfly ids

`meta2cfids` converts a table of neurons into ids that can be passed to
functions such as
[`cf_meta`](https://natverse.org/coconatfly/reference/cf_meta.md) or
[`cf_cosine_plot`](https://natverse.org/coconatfly/reference/cf_cosine_plot.md),
or into the equivalent
[`cf_ids`](https://natverse.org/coconatfly/reference/cf_ids.md) call to
paste into a script. By default it reads the clipboard, so it can be
used directly on a selection copied from
[bigclust](https://github.com/flyconnectome/bigclust-web).

## Usage

``` r
meta2cfids(x = NULL, ..., rval = c("ids", "call"))
```

## Arguments

- x:

  A `data.frame` or tab/comma separated text including a header row (one
  string or one element per line). The default `NULL` reads such text
  from the clipboard.

- ...:

  Additional arguments passed to
  [`cf_add_key`](https://natverse.org/coconatfly/reference/cf_add_key.md)
  e.g. to specify the id or dataset columns.

- rval:

  Whether to return `"ids"` (the default) or a `"call"`.

## Value

A list of ids with class `cidlist`, just like
[`cf_ids`](https://natverse.org/coconatfly/reference/cf_ids.md) or, when
`rval="call"`, a string containing R code for a `cf_ids` call.

## Details

In bigclust, select some neurons and then choose *Selection -\> Copy to
Clipboard -\> Meta Data*. The *IDs* option is not sufficient because it
does not record which dataset each neuron comes from.

Duplicate neurons and rows with a missing id or dataset are dropped. Use
[`cf_add_key`](https://natverse.org/coconatfly/reference/cf_add_key.md)
if you want to keep the rest of the metadata; its documentation explains
how id and dataset columns are identified.

With `rval="ids"` the ids are returned exactly as they appear in `x`.
Running the code produced by `rval="call"` may contact servers and, for
`fanc` and `banc`, update ids to the materialisation version currently
in use.

## See also

[`cf_add_key`](https://natverse.org/coconatfly/reference/cf_add_key.md),
[`cf_ids`](https://natverse.org/coconatfly/reference/cf_ids.md)

## Examples

``` r
sel <- "id\tlabel\tdataset
720575940622846090\tCB2078\tFlyWire
54024\tSLP089\tMaleCNS
71099\tSLP089\tMaleCNS
450609788\tSLP089\tHemibrain"
meta2cfids(sel)
#> flywire [1 ids]: 720575940622846090
#> hemibrain [1 ids]: 450609788
#> malecns [2 ids]: 54024 71099
meta2cfids(sel, rval = "call")
#> cf_ids(
#>   flywire = "720575940622846090",
#>   hemibrain = "450609788",
#>   malecns = c("54024", "71099")
#> )

if (FALSE) { # \dontrun{
# read selection directly from the clipboard
cf_cosine_plot(meta2cfids())
} # }
```
