# Add coconatfly keys to a metadata table from any source

`cf_add_key` takes a table of neurons, for example copied from another
tool or read from a file, works out which columns contain the ids and
datasets and adds a column of
[`keys`](https://natverse.org/coconatfly/reference/keys.md).

## Usage

``` r
cf_add_key(
  x = NULL,
  idcol = NULL,
  datasetcol = NULL,
  datasets = NULL,
  keycol = "key"
)
```

## Arguments

- x:

  A `data.frame` or tab/comma separated text including a header row (one
  string or one element per line). The default `NULL` reads such text
  from the clipboard.

- idcol, datasetcol:

  Names of the columns containing ids and datasets. The default `NULL`
  finds them automatically (see details).

- datasets:

  Either a single dataset name that applies to every row, or a named
  vector translating the names used in `x` to coconatfly datasets e.g.
  `c(Left="flywire")`.

- keycol:

  Name of the key column to add.

## Value

`x` as a data.frame with an additional key column. Rows with a missing
id or dataset have an `NA` key. An id of 0 counts as missing since it is
widely used to mean that there is no segment.

## Details

The id column is recognised by name, ignoring case and punctuation:
`id`, `bodyid`, `root_id`, `pt_root_id`, `root_783`, `segment_id`,
`neuron_id` and close variants. The dataset column can be called
`dataset`, `dataset_name` or `connectome`. If there are no matches or
more than one then you will get an error asking you to specify the
column.

Dataset names can be full names or abbreviations known to coconatfly as
well as common variants such as `"MaleCNS"`, `"male-cns:v0.9"`, `"FAFB"`
or `"flywire_783"`. Version information is ignored and no servers are
contacted, so ids are not checked against the dataset versions that you
are currently using. Any other name is an error unless you translate it
with the `datasets` argument.

If `x` already has a `keycol` column containing valid keys then these
are kept and only missing keys are filled in, when there are id and
dataset columns to do so. Specify `idcol`, `datasetcol` or `datasets` to
replace the whole column.

## See also

[`meta2cfids`](https://natverse.org/coconatfly/reference/meta2cfids.md),
[`keys`](https://natverse.org/coconatfly/reference/keys.md),
[`cf_datasets`](https://natverse.org/coconatfly/reference/cf_datasets.md)

## Examples

``` r
df <- data.frame(bodyId = c("54024", "450609788"),
                 dataset = c("male-cns:v0.9", "hemibrain:v1.2.1"))
cf_add_key(df)
#>      bodyId          dataset          key
#> 1     54024    male-cns:v0.9     mc:54024
#> 2 450609788 hemibrain:v1.2.1 hb:450609788
# table for a single dataset
cf_add_key(data.frame(root_id = "720575940622846090"), datasets = "flywire")
#>              root_id                   key
#> 1 720575940622846090 fw:720575940622846090
# unusual column and dataset names
cf_add_key(data.frame(neuron = c("54024", "71099"), brain = "Male"),
           idcol = "neuron", datasetcol = "brain",
           datasets = c(Male = "malecns"))
#>   neuron brain      key
#> 1  54024  Male mc:54024
#> 2  71099  Male mc:71099
```
