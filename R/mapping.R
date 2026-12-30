# Shared cell type labels across datasets
#
# A mapping gives each neuron a label that means the same in every dataset, in
# the format used by cocoa (https://github.com/flyconnectome/cocoa): a table
# with columns dataset, id and label.

# private function to turn a mapping into a table with columns key, dataset and
# shared_label. The result has class cf_mapping, so that functions which call
# each other only do this once.
prepare_mapping <- function(x) {
  if(is.null(x) || inherits(x, 'cf_mapping')) return(x)
  if(is.character(x)) x=read_mapping(x)
  if(!is.data.frame(x))
    stop("`mapping` must be a data.frame or the path to a parquet, arrow, ",
         "feather or csv file.")
  missing_cols=setdiff(c("dataset", "id", "label"), colnames(x))
  if(length(missing_cols)>0)
    stop("`mapping` must have columns dataset, id and label. Missing: ",
         paste(missing_cols, collapse = ", "))

  label=as.character(x$label)
  # mappings can cover datasets that we do not know, which is only a problem
  # if they are requested. See check_mapping().
  uds=unique(as.character(x$dataset))
  known=vapply(uds, function(d)
    tryCatch(standardise_datasets(d), error=function(e) NA_character_),
    character(1))
  ds=unname(known[match(as.character(x$dataset), uds)])

  ok=!is.na(ds) & !is.na(label) & nzchar(label)
  df=data.frame(dataset=ds[ok], id=clean_ids(x$id[ok]), shared_label=label[ok])
  df=df[!is.na(df$id), , drop=FALSE]
  df$key=keys(df)
  # like cocoa, use the first label for each neuron
  df=df[!duplicated(df$key), c("key", "dataset", "shared_label")]
  structure(df, class=c("cf_mapping", "data.frame"),
            unknown_datasets=uds[is.na(known) & !is.na(uds)])
}

# private function to read a mapping from disk
read_mapping <- function(path) {
  checkmate::assert_string(path)
  if(!file.exists(path))
    stop("There is no `mapping` file: ", path)
  ext=tolower(sub(".*\\.", "", basename(path)))
  # NB ids must be read as character since flywire ids are too big for doubles
  if(identical(ext, "csv"))
    return(utils::read.csv(path, colClasses = 'character',
                           na.strings = c('', 'NA'), check.names = FALSE))
  if(!ext %in% c("parquet", "arrow", "feather"))
    stop("`mapping` must be a parquet, arrow, feather or csv file, not: ", path)
  if(!requireNamespace('arrow', quietly = TRUE))
    stop("Please install suggested package arrow to read ", ext, " files:\n",
         "install.packages('arrow')")
  # NB .arrow is now the recommended extension for (version 2) feather files
  if(identical(ext, "parquet")) arrow::read_parquet(path)
  else arrow::read_ipc_file(path)
}

# private function to check that a prepared mapping covers all these datasets
check_mapping <- function(mapping, datasets) {
  nolabels=setdiff(datasets, mapping$dataset)
  if(length(nolabels)==0) return(invisible(mapping))
  covered=unique(mapping$dataset)
  unknown=attr(mapping, 'unknown_datasets')
  stop("`mapping` has no labels for: ", paste(nolabels, collapse = ", "),
       "\nDatasets with labels: ",
       if(length(covered)>0) paste(covered, collapse = ", ") else "none",
       if(length(unknown)>0)
         paste0("\nUnknown datasets: ", paste(unknown, collapse = ", ")),
       call. = FALSE)
}

# private function to look up the shared label for each key, NA if there is none
shared_labels <- function(keys, mapping) {
  mapping$shared_label[match(keys, mapping$key)]
}

# private function to count how many of these datasets have each label according
# to the mapping, whether or not it was found amongst the partners
# returns 0 for NA labels
count_label_datasets <- function(labels, mapping, datasets) {
  n <- as.data.frame(mapping) %>%
    dplyr::filter(.data$dataset %in% datasets) %>%
    dplyr::distinct(.data$dataset, .data$shared_label) %>%
    dplyr::count(.data$shared_label, name = 'nd')
  dplyr::coalesce(n$nd[match(labels, n$shared_label)], 0L)
}
