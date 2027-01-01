# Cell type labels shared by the hemibrain and male CNS datasets
#
# The annotations come from neuPrint, which needs a token. The labels are worked
# out by cocoa (https://github.com/flyconnectome/cocoa), which we run with uv
# (https://docs.astral.sh/uv/) so that it does not have to be installed.
#
# Please also update the versions in R/data.R if you change any of these

hemibrain <- "hemibrain:v1.2.3"
malecns <- "male-cns:v1.0.1"
cocoa <- "cocoa-connectomics==1.0.0rc3"

td <- tempfile("mapping")
dir.create(td)

# fetch these fields for neurons that have at least one of the labels
fetch_annotations <- function(dataset, labels, other = NULL) {
  fields <- c(labels, other)
  q <- paste0("MATCH (n:Segment) WHERE ",
              paste0("n.", labels, " IS NOT NULL", collapse = " OR "),
              " RETURN toString(n.bodyId) AS id, ",
              paste0("toString(n.", fields, ") AS ", fields, collapse = ", "))
  conn <- neuprintr::neuprint_login(dataset = dataset)
  res <- neuprintr::neuprint_fetch_custom(q, conn = conn, dataset = dataset,
                                          timeout = 100)
  neuprintr::neuprint_list2df(res)
}

hb <- fetch_annotations(hemibrain, "type")
mc <- fetch_annotations(
  malecns, c("type", "flywireType", "hemibrainType", "mancType", "group",
             "instance"), c("somaSide", "rootSide"))
# cocoa needs to know which neurons are on the midline
side <- dplyr::coalesce(mc$somaSide, mc$rootSide)
mc$side <- unname(c(L = "left", R = "right", M = "center")[side])

write.csv(hb, file.path(td, "hemibrain.csv"), row.names = FALSE, na = "")
write.csv(mc, file.path(td, "malecns.csv"), row.names = FALSE, na = "")

writeLines('
import sys
import cocoa as cc
import pandas as pd

labels = []
for ds in ("hemibrain", "malecns"):
    x = pd.read_csv(f"{sys.argv[1]}/{ds}.csv", dtype=str, keep_default_na=False,
                    na_values=[""])
    x["id"] = x.id.astype("int64")
    labels.append(cc.make_labels(x, cc.RECIPES[ds], ds))
cc.GraphMapper().map(pd.concat(labels)).to_csv(f"{sys.argv[1]}/mapping.csv",
                                               index=False)
', file.path(td, "map.py"))
status <- system2("uv", c("run", "--no-project", "--python", "3.12",
                          "--with", cocoa, "python", file.path(td, "map.py"),
                          td))
stopifnot(status == 0)

mapping <- read.csv(file.path(td, "mapping.csv"), colClasses = "character")
stopifnot(!anyNA(mapping), !anyDuplicated(mapping[c("dataset", "id")]))
mapping$id <- bit64::as.integer64(mapping$id)
mapping$dataset <- factor(mapping$dataset)
mapping$label <- factor(mapping$label)
# sorting by id makes a smaller file, as do factors and 64 bit ids
mapping <- mapping[order(mapping$dataset, mapping$id), ]
hemibrain_malecns_mapping <- data.frame(
  mapping[c("dataset", "id", "label")], row.names = NULL)

# version = 2 since we do not otherwise depend on R >= 3.5
usethis::use_data(hemibrain_malecns_mapping, overwrite = TRUE, compress = "xz",
                  version = 2)
