#' Add coconatfly keys to a metadata table from any source
#'
#' @description \code{cf_add_key} takes a table of neurons, for example copied
#'   from another tool or read from a file, works out which columns contain the
#'   ids and datasets and adds a column of \code{\link{keys}}.
#'
#' @details The id column is recognised by name, ignoring case and punctuation:
#'   \code{id}, \code{bodyid}, \code{root_id}, \code{pt_root_id},
#'   \code{root_783}, \code{segment_id}, \code{neuron_id} and close variants. The
#'   dataset column can be called \code{dataset}, \code{dataset_name} or
#'   \code{connectome}. If there are no matches or more than one then you will
#'   get an error asking you to specify the column.
#'
#'   Dataset names can be full names or abbreviations known to coconatfly as well
#'   as common variants such as \code{"MaleCNS"}, \code{"male-cns:v0.9"},
#'   \code{"FAFB"} or \code{"flywire_783"}. Version information is ignored and no
#'   servers are contacted, so ids are not checked against the dataset versions
#'   that you are currently using. Any other name is an error unless you
#'   translate it with the \code{datasets} argument.
#'
#'   If \code{x} already has a \code{keycol} column containing valid keys then
#'   these are kept and only missing keys are filled in, when there are id and
#'   dataset columns to do so. Specify \code{idcol}, \code{datasetcol} or
#'   \code{datasets} to replace the whole column.
#'
#' @param x A \code{data.frame} or tab/comma separated text including a header
#'   row (one string or one element per line). The default \code{NULL} reads such
#'   text from the clipboard.
#' @param idcol,datasetcol Names of the columns containing ids and datasets. The
#'   default \code{NULL} finds them automatically (see details).
#' @param datasets Either a single dataset name that applies to every row, or a
#'   named vector translating the names used in \code{x} to coconatfly datasets
#'   e.g. \code{c(Left="flywire")}.
#' @param keycol Name of the key column to add.
#'
#' @return \code{x} as a data.frame with an additional key column. Rows with a
#'   missing id or dataset have an \code{NA} key. An id of 0 counts as missing
#'   since it is widely used to mean that there is no segment.
#' @export
#' @seealso \code{\link{meta2cfids}}, \code{\link{keys}},
#'   \code{\link{cf_datasets}}
#' @examples
#' df <- data.frame(bodyId = c("54024", "450609788"),
#'                  dataset = c("male-cns:v0.9", "hemibrain:v1.2.1"))
#' cf_add_key(df)
#' # table for a single dataset
#' cf_add_key(data.frame(root_id = "720575940622846090"), datasets = "flywire")
#' # unusual column and dataset names
#' cf_add_key(data.frame(neuron = c("54024", "71099"), brain = "Male"),
#'            idcol = "neuron", datasetcol = "brain",
#'            datasets = c(Male = "malecns"))
cf_add_key <- function(x=NULL, idcol=NULL, datasetcol=NULL, datasets=NULL,
                       keycol="key") {
  x=read_meta_table(x)
  autokey=is.null(idcol) && is.null(datasetcol) && is.null(datasets)
  if(autokey && !all(is.na(x[[keycol]]))) {
    if(has_valid_keys(x[[keycol]])) return(fill_keys(x, keycol))
    stop("Column `", keycol, "` already exists but does not contain valid keys.\n",
         "Please specify `idcol` to replace it or, for `cf_add_key`, `keycol` to\n",
         "choose another name.")
  }

  idcol=find_meta_col(x, idcol, type = 'id')
  ids=clean_ids(x[[idcol]])

  onedataset=!is.null(datasets) && is.null(names(datasets))
  if(onedataset) {
    if(length(datasets)!=1 || !is.null(datasetcol))
      stop("`datasets` must be a named vector unless it is a single dataset ",
           "that applies to every row.")
    ds=rep(standardise_datasets(datasets), nrow(x))
  } else {
    datasetcol=find_meta_col(x, datasetcol, type = 'dataset')
    ds=standardise_datasets(x[[datasetcol]], map = datasets)
  }

  ok=!is.na(ids) & !is.na(ds)
  kk=rep(NA_character_, nrow(x))
  kk[ok]=keys(data.frame(id=ids[ok], dataset=ds[ok]))
  x[[keycol]]=kk
  x
}

#' Convert a metadata table from any source into coconatfly ids
#'
#' @description \code{meta2cfids} converts a table of neurons into ids that can
#'   be passed to functions such as \code{\link{cf_meta}} or
#'   \code{\link{cf_cosine_plot}}, or into the equivalent \code{\link{cf_ids}}
#'   call to paste into a script. By default it reads the clipboard, so it can be
#'   used directly on a selection copied from
#'   \href{https://github.com/flyconnectome/bigclust-web}{bigclust}.
#'
#' @details In bigclust, select some neurons and then choose \emph{Selection ->
#'   Copy to Clipboard -> Meta Data}. The \emph{IDs} option is not sufficient
#'   because it does not record which dataset each neuron comes from.
#'
#'   Duplicate neurons and rows with a missing id or dataset are dropped. Use
#'   \code{\link{cf_add_key}} if you want to keep the rest of the metadata; its
#'   documentation explains how id and dataset columns are identified.
#'
#'   With \code{rval="ids"} the ids are returned exactly as they appear in
#'   \code{x}. Running the code produced by \code{rval="call"} may contact
#'   servers and, for \code{fanc} and \code{banc}, update ids to the
#'   materialisation version currently in use.
#'
#' @inheritParams cf_add_key
#' @param ... Additional arguments passed to \code{\link{cf_add_key}} e.g. to
#'   specify the id or dataset columns.
#' @param rval Whether to return \code{"ids"} (the default) or a \code{"call"}.
#'
#' @return A list of ids with class \code{cidlist}, just like
#'   \code{\link{cf_ids}} or, when \code{rval="call"}, a string containing R code
#'   for a \code{cf_ids} call.
#' @export
#' @seealso \code{\link{cf_add_key}}, \code{\link{cf_ids}}
#' @examples
#' sel <- "id\tlabel\tdataset
#' 720575940622846090\tCB2078\tFlyWire
#' 54024\tSLP089\tMaleCNS
#' 71099\tSLP089\tMaleCNS
#' 450609788\tSLP089\tHemibrain"
#' meta2cfids(sel)
#' meta2cfids(sel, rval = "call")
#'
#' \dontrun{
#' # read selection directly from the clipboard
#' cf_cosine_plot(meta2cfids())
#' }
meta2cfids <- function(x=NULL, ..., rval=c("ids", "call")) {
  rval=match.arg(rval)
  kk=cf_add_key(x, ..., keycol="key")$key
  # NB keys already present in x could still have the missing id 0
  kk=unique(kk[!is.na(kk) & !endsWith(kk, ":0")])
  if(length(kk)==0)
    stop("No neurons with both an id and a dataset!")
  # NB keys2list does not support registered datasets with abbreviations like f2
  ids=split(sub(".*:", "", kk), lengthen_datasets(sub(":.*", "", kk)))
  # ids are all numeric so there are no queries to expand
  ids=do.call(cf_ids, c(ids, list(expand=FALSE)))
  attr(ids, 'expanded') <- TRUE
  if(identical(rval, "call")) cf_ids_call(ids) else ids
}

# private function to fill in any missing keys when we have ids and datasets
fill_keys <- function(x, keycol) {
  todo=is.na(x[[keycol]])
  if(!any(todo)) return(x)
  idcol=find_meta_col(x, type = 'id', mustWork = FALSE)
  datasetcol=find_meta_col(x, type = 'dataset', mustWork = FALSE)
  if(is.null(idcol) || is.null(datasetcol)) return(x)
  x[[keycol]][todo]=cf_add_key(x[todo, , drop=FALSE], idcol = idcol,
                               datasetcol = datasetcol, keycol = keycol)[[keycol]]
  x
}

# private function to read a metadata table from text or the clipboard
read_meta_table <- function(x=NULL) {
  if(is.data.frame(x)) return(as.data.frame(x))
  if(is.null(x)) {
    if(!requireNamespace('clipr', quietly = TRUE))
      stop("Please install suggested package clipr to read from the clipboard:\n",
           "install.packages('clipr')")
    x=clipr::read_clip()
  }
  if(!is.character(x) || !any(nzchar(trimws(x))))
    stop("x must be a data.frame or tab/comma separated text")
  x=unlist(strsplit(x, "\r?\n"))
  x=x[cumsum(nzchar(trimws(x)))>0]
  sep=if(grepl("\t", x[1])) "\t" else ","
  # read.table would silently shift columns / merge rows for malformed input
  con=textConnection(x)
  on.exit(close(con))
  # NB NA for lines ending inside a quoted field
  nf=utils::count.fields(con, sep = sep, quote = '"', comment.char = "",
                         blank.lines.skip = FALSE)
  bad=which(is.na(nf) | nf>nf[1])
  if(length(bad)>0)
    stop("Unable to parse text. Please check for unbalanced quotes, line breaks ",
         "within fields\nor more fields than column names at line(s): ",
         paste(utils::head(bad), collapse = ", "))
  # NB ids must be read as character since flywire ids are too big for doubles
  utils::read.table(text = x, sep = sep, header = TRUE, quote = '"',
                    comment.char = "", fill = TRUE, colClasses = 'character',
                    na.strings = c('', 'NA'), check.names = FALSE, row.names = NULL)
}

# private function to find the column of a table containing ids or datasets
# mustWork=FALSE returns NULL if there is no such column (>1 is still an error)
find_meta_col <- function(x, col=NULL, type=c("id", "dataset"), mustWork=TRUE) {
  type=match.arg(type)
  arg=paste0(type, "col")
  if(!is.null(col)) {
    if(!col %in% colnames(x))
      stop("There is no column `", col, "`. Please check `", arg, "`.")
    return(col)
  }
  pattern <- switch(
    type,
    id="^(id|(neuron|body|segment|seg|root|ptroot)ids?|root(id)?[0-9]{3})$",
    dataset="^(datasets?|datasetname|connectome)$")
  cands=grep(pattern, gsub("[^a-z0-9]", "", tolower(colnames(x))))
  if(length(cands)==1) return(colnames(x)[cands])
  if(length(cands)==0 && !mustWork) return(NULL)
  problem <- if(length(cands)==0)
    paste0("Unable to find a column of ", type, "s. Columns are: ",
           paste(colnames(x), collapse = ", "))
  else
    paste0("More than one possible ", type, " column: ",
           paste(colnames(x)[cands], collapse = ", "))
  stop(problem, "\nPlease specify `", arg, "`",
       if(identical(type, "dataset")) " or, for a single dataset, `datasets`", ".")
}

# private function to convert ids to character, checking that they are valid
clean_ids <- function(ids) {
  if(is.factor(ids)) ids=as.character(ids)
  if(is.double(ids) && !bit64::is.integer64(ids)) {
    if(any(ids >= 2^53, na.rm = TRUE))
      stop("Numeric ids have lost precision. Please read them as character or integer64.")
    if(any(ids %% 1 != 0, na.rm = TRUE))
      stop("Numeric ids must be whole numbers. Please check `idcol`.")
  }
  nas=is.na(ids)
  ids=trimws(coconat::id2char(ids))
  # 0 is used as a placeholder for no segment
  ids[nas | ids %in% c("", "0")]=NA_character_
  # only accept ids that make valid keys (the dataset does not matter here)
  bad=!is.na(ids) & !is_key(paste0("fw:", ids))
  if(any(bad))
    stop("Invalid ids: ", paste(utils::head(unique(ids[bad])), collapse = ", "))
  ids
}

# private function to check for a column of keys for known datasets
has_valid_keys <- function(x) {
  x=x[!is.na(x)]
  all(is_key(x)) &&
    all(sub(":.*", "", x) %in% coconat:::dataset_shortnames('coconatfly'))
}

# private function to map dataset names used by other tools to coconatfly names
# map is an optional named vector of the form c(<foreign name>=<coconatfly name>)
standardise_datasets <- function(ds, map=NULL) {
  ds=trimws(as.character(ds))
  ds[!nzchar(ds)]=NA_character_
  uds=unique(ds[!is.na(ds)])
  if(length(uds)==0) return(ds)

  shortnames=coconat:::dataset_shortnames('coconatfly')
  known=c(cf_datasets(), names(shortnames))
  names(known)=c(cf_datasets(), shortnames)
  known=c(known, fafb="flywire", fafbflywire="flywire", flywirefafb="flywire",
          flywire783="flywire", mcns="malecns", cns="malecns", malevnc="manc")
  # user translations come first so that they take precedence
  if(length(map)>0)
    known=c(structure(standardise_datasets(map), names=tolower(names(map))), known)

  res <- vapply(uds, function(d) {
    ld=tolower(d)
    # remove versions e.g. male-cns:v0.9, flywire_783
    # NB must leave datasets like flywire2 or flywire_2 alone
    nd=sub("(v[0-9][0-9.]*|[-_ ]([0-9]+[.][0-9.]+|[0-9]{3,}))$", "",
           sub(":.*", "", ld))
    # try as is, then without punctuation, then also without version
    cands=c(ld, gsub("[^a-z0-9]", "", c(ld, nd)))
    cands=cands[cands %in% names(known)]
    if(length(cands)>0) return(known[[cands[1]]])
    # NB no partial matching since e.g. Male could be malecns or manc
    stop("Unknown dataset: '", d, "'. Please use `datasets` to translate it to one of:\n",
         paste(cf_datasets(), collapse = ", "), call. = FALSE)
  }, character(1))
  unname(res[match(ds, uds)])
}

# private function to turn a list of ids into code for a cf_ids call
cf_ids_call <- function(ids) {
  args=vapply(names(ids), function(n) {
    x=paste0('"', ids[[n]], '"', collapse = ", ")
    if(length(ids[[n]])>1) x=paste0("c(", x, ")")
    # wrap long id vectors
    n=deparse(as.name(n), backtick = TRUE)
    paste(strwrap(paste(n, "=", x), width = 78, indent = 2, exdent = 4),
          collapse = "\n")
  }, character(1))
  glue::as_glue(paste0("cf_ids(\n", paste(args, collapse = ",\n"), "\n)"))
}
