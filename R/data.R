#' Cell type labels shared by the hemibrain and male CNS datasets
#'
#' @description A table giving neurons of the same cell type the same label in
#'   both datasets, for the \code{mapping} argument of functions such as
#'   \code{\link{cf_cosine_plot}} and \code{\link{cf_partners}}.
#'
#' @details The labels were worked out by the \code{GraphMapper} of
#'   \href{https://github.com/flyconnectome/cocoa}{cocoa} 1.0.0rc3 with default
#'   settings, using the neuPrint annotations of \code{hemibrain:v1.2.3} and
#'   \code{male-cns:v1.0.1}. Only labels that exist in both datasets are included.
#'   Almost all are the name of a type in at least one of the datasets. When
#'   several types from one dataset match a single type in the other then they all
#'   have the same label. For example the hemibrain types \code{AOTU018} and
#'   \code{AOTU031} are both labelled \code{AOTU018}.
#'
#'   Convert \code{label} to character before making your own changes. See
#'   \code{data-raw/hemibrain_malecns_mapping.R} in the source package for how to
#'   update the table.
#'
#' @format A \code{data.frame} with one row for each of 53,369 neurons:
#'   \describe{
#'   \item{dataset}{\code{hemibrain} or \code{malecns} (factor)}
#'   \item{id}{The body id (\code{integer64})}
#'   \item{label}{The shared label (factor)}
#'   }
#' @source \url{https://neuprint.janelia.org}
#' @docType data
#' @seealso \code{\link{cf_partners}} for the format of mappings
#' @examples
#' head(hemibrain_malecns_mapping)
#' # number of labels and of neurons in each dataset
#' nlevels(hemibrain_malecns_mapping$label)
#' table(hemibrain_malecns_mapping$dataset)
#' \dontrun{
#' cf_cosine_plot(cf_ids("/type:LAL0.+", datasets=c("hemibrain", "malecns")),
#'   mapping=hemibrain_malecns_mapping)
#' }
"hemibrain_malecns_mapping"
