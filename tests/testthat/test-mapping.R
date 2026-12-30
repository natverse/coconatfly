# Offline tests of shared cell type labels. The functions that fetch partners are
# replaced by a small network, so that cf_partners itself is also tested.
#
#   query           partner  type  label          weight
#   hb:10001 ->     10011    A     A1             10
#                   10012    B     B1,B2          5
#                   10013    C     C1             5      not a partner in malecns
#                   10014    D                    3      no label
#                   10015    E     E1             2      no such label in malecns
#   mc:20001 ->     20011    A1    A1             20
#                   20012    B1    B1,B2          6      B is split in malecns
#                   20013    B2    B1,B2          4
#   second layer    10011 -> 10021 (X), 10014 -> 10022 (Y)
#                   20011 -> 20021 (X1), 20012 -> 20022 (Y1)
hb_edges <- data.frame(
  pre_id  = c(10001, 10001, 10001, 10001, 10001, 10011, 10014),
  post_id = c(10011, 10012, 10013, 10014, 10015, 10021, 10022),
  weight  = c(10, 5, 5, 3, 2, 8, 8),
  type    = c("A", "B", "C", "D", "E", "X", "Y"))
mc_edges <- data.frame(
  pre_id  = c(20001, 20001, 20001, 20011, 20012),
  post_id = c(20011, 20012, 20013, 20021, 20022),
  weight  = c(20, 6, 4, 8, 8),
  type    = c("A1", "B1", "B2", "X1", "Y1"))

test_mapping <- function() data.frame(
  dataset = rep(c("hemibrain", "malecns"), c(8, 8)),
  id = c(10001, 10011, 10012, 10013, 10014, 10015, 10021, 10022,
         20001, 20011, 20012, 20013, 20031, 20032, 20021, 20022),
  label = c("Q", "A1", "B1,B2", "C1", NA, "E1", "X1", "Y1",
            "Q", "A1", "B1,B2", "B1,B2", "C1", "", "X1", "Y1"),
  side = "right")

local_test_partners <- function(env = parent.frame()) {
  find_partners <- function(edges) function(ids, partners, threshold, ...) {
    query <- if(partners=="outputs") edges$pre_id else edges$post_id
    e <- edges[as.character(query) %in% as.character(ids) &
                 edges$weight >= threshold, ]
    e$side <- rep("R", nrow(e))
    e$class <- rep("central", nrow(e))
    e
  }
  details <- coconat:::dataset_details
  testthat::local_mocked_bindings(
    dataset_details = function(query, namespace) {
      d <- as.list(details(query, namespace = namespace))
      d$partnerfun <- find_partners(hb_edges)
      d
    }, .package = "coconat", .env = env)
  # keep a record of the arguments for malecns
  ma_used <- new.env()
  testthat::local_mocked_bindings(
    .malecns_partners = function(args, ma) {
      ma_used$ma <- ma
      do.call(find_partners(mc_edges), args)
    }, .env = env)
  ma_used
}
q <- c("hb:10001", "mc:20001")
quietly <- suppressMessages

test_that("prepare_mapping standardises a table", {
  m <- prepare_mapping(test_mapping())
  expect_s3_class(m, "cf_mapping")
  # NA and empty labels are dropped
  expect_equal(nrow(m), 14L)
  expect_false(any(c("hb:10014", "mc:20032") %in% m$key))
  expect_equal(shared_labels(c("mc:20012", "hb:10014", "hb:20012"), m),
               c("B1,B2", NA, NA))
  # only done once
  expect_identical(prepare_mapping(m), m)
  expect_null(prepare_mapping(NULL))

  # dataset names used by other tools, factors, and the first label is used
  m2 <- prepare_mapping(data.frame(
    dataset = factor(c("male-cns:v1.0.1", "hemibrain:v1.2.1", "malecns")),
    id = c("20011", "10011", "20011"), label = factor(c("A1", "A1", "other"))))
  expect_equal(as.data.frame(m2[c("key", "shared_label")]),
               data.frame(key = c("mc:20011", "hb:10011"), shared_label = "A1"),
               ignore_attr = TRUE)

  expect_error(prepare_mapping(test_mapping()[-3]), "Missing: label")
  expect_error(prepare_mapping(1:3), "must be a data.frame or the path")
})

test_that("mappings keep 18 digit ids and ignore unknown datasets", {
  ids <- c("720575940622846090", "720575940622846091")
  df <- data.frame(dataset = c("flywire", "flywire", "aedes"),
                   id = c(ids, "720575940622846092"), label = c("A", "B", "A"))
  keys <- paste0("fw:", ids)
  m <- prepare_mapping(df)
  expect_equal(m$key, keys)
  df64 <- df
  df64$id <- bit64::as.integer64(df$id)
  expect_equal(prepare_mapping(df64)$key, keys)
  # precision has already been lost
  dfnum <- df
  dfnum$id <- as.numeric(df$id)
  expect_error(prepare_mapping(dfnum), "lost precision")

  expect_silent(check_mapping(m, "flywire"))
  expect_error(check_mapping(m, c("flywire", "hemibrain")),
               "no labels for: hemibrain.*labels: flywire.*Unknown datasets: aedes")
})

test_that("mappings can be read from disk", {
  df <- data.frame(dataset = c("flywire", "malecns"),
                   id = bit64::as.integer64(c("720575940622846090", "20011")),
                   label = c("A1,B2", "A1,B2"))
  m <- prepare_mapping(df)
  td <- withr::local_tempdir()
  f <- file.path(td, "mapping.csv")
  dfc <- df
  dfc$id <- as.character(df$id)
  write.csv(dfc, f, row.names = FALSE)
  expect_equal(prepare_mapping(f), m)
  expect_error(prepare_mapping(file.path(td, "none.csv")), "There is no")
  file.create(file.path(td, "mapping.json"))
  expect_error(prepare_mapping(file.path(td, "mapping.json")),
               "must be a parquet, arrow, feather or csv")

  skip_if_not_installed("arrow")
  f <- file.path(td, "mapping.parquet")
  # pandas categories are factors
  df$label <- factor(df$label)
  arrow::write_parquet(df, f)
  expect_equal(prepare_mapping(f), m)
  for(ext in c("arrow", "feather")) {
    f <- file.path(td, paste0("mapping.", ext))
    arrow::write_ipc_file(df, f)
    expect_equal(prepare_mapping(f), m)
  }
})

test_that("cf_partners adds shared labels", {
  local_test_partners()
  pp <- cf_partners(q, partners = "outputs", mapping = test_mapping())
  expect_equal(pp$shared_label,
               c("A1", "B1,B2", "C1", NA, "E1", "A1", "B1,B2", "B1,B2"))
  # nothing else changes
  pp$shared_label <- NULL
  expect_equal(pp, cf_partners(q, partners = "outputs"))
  # the label is for the partner and not for the query
  pp <- cf_partners("hb:10011", partners = "inputs", mapping = test_mapping())
  expect_equal(pp$shared_label, "Q")
  l <- cf_partners(list(hemibrain = 10001, malecns = 20001), bind.rows = FALSE,
                   partners = "outputs", mapping = test_mapping())
  expect_equal(l$malecns$shared_label, c("A1", "B1,B2", "B1,B2"))

  # a dataset without partners still has the column
  expect_warning(
    pp <- cf_partners(q, partners = "outputs", threshold = 15,
                      mapping = test_mapping()), "no outputs found")
  expect_equal(pp$shared_label, "A1")
})

test_that("cf_partners reports mappings that do not fit", {
  local_test_partners()
  m <- test_mapping()
  expect_error(cf_partners(q, partners = "outputs",
                           mapping = subset(m, dataset == "malecns")),
               "no labels for: hemibrain")
  # as if ids were from another version
  m$id[m$dataset == "hemibrain"] <- m$id[m$dataset == "hemibrain"] + 50000
  expect_warning(cf_partners(q, partners = "outputs", mapping = m),
                 "None of the outputs found for `hemibrain`")
})

test_that("multi_connection_table matches partners by shared label", {
  used <- local_test_partners()
  # no types have the same name
  expect_equal(nrow(quietly(multi_connection_table(q, "outputs",
                                                   check_missing = FALSE))), 0L)
  # which is why foreign types are used without a mapping
  expect_equal(used$ma, list(prefer.foreign = TRUE))

  expect_message(
    mct <- multi_connection_table(q, "outputs", mapping = test_mapping()),
    "Keeping 6/8 output connections with total weight 50/55")
  expect_null(used$ma)
  # C1 is only a partner in hemibrain but exists in malecns, unlike E1
  expect_equal(mct$shared_label, c("A1", "B1,B2", "C1", "A1", "B1,B2", "B1,B2"))
  expect_equal(mct$type, c("A", "B", "C", "A1", "B1", "B2"))

  # unlabelled partners can never be matched
  for(n in c(1, 0, -1, -2)) {
    mct1 <- quietly(multi_connection_table(q, "outputs", min_datasets = n,
                                           mapping = test_mapping()))
    expect_setequal(mct1$shared_label, c("A1", "B1,B2", "C1", "E1"))
  }

  quietly(multi_connection_table(q, "outputs", mapping = test_mapping(),
                                 prefer.foreign = TRUE))
  expect_equal(used$ma, list(prefer.foreign = TRUE))

  # another group can be used but still has the labels
  mct2 <- quietly(multi_connection_table(q, "outputs", group = "class",
                                         mapping = test_mapping()))
  expect_equal(nrow(mct2), 8L)
  expect_true(anyNA(mct2$shared_label))
  expect_equal(used$ma, list(prefer.foreign = TRUE))
})

test_that("requested datasets count even if they have no partners", {
  local_test_partners()
  # only malecns has a partner at this threshold
  labels <- function(mapping) {
    mct <- quietly(suppressWarnings(
      multi_connection_table(q, "outputs", threshold = 15, mapping = mapping)))
    mct$shared_label
  }
  m <- test_mapping()
  expect_equal(labels(m), "A1")
  m$label[m$id == 20011] <- "malecns only"
  expect_equal(labels(m), character())
})

test_that("cf_cosine_plot uses shared labels", {
  local_test_partners()
  # hb and mc weights for A1, B1/B2 and C1
  x <- c(10, 5, 5)
  y <- c(20, 10, 0)
  expected <- sum(x * y) / sqrt(sum(x^2) * sum(y^2))
  cm <- quietly(cf_cosine_plot(q, partners = "outputs", threshold = 1,
                               mapping = test_mapping(), labRow = q,
                               matrix = TRUE))
  expect_equal(cm["hb:10001", "mc:20001"], expected)

  # the same via a connection table
  mct <- quietly(multi_connection_table(q, "outputs", mapping = test_mapping()))
  expect_equal(cf_cosine_plot(mct, labRow = q, matrix = TRUE), cm)
  expect_equal(cf_cosine_plot(mct, labRow = q, matrix = TRUE, group = TRUE), cm)
  # unless another group was chosen
  cm2 <- cf_cosine_plot(mct, labRow = q, matrix = TRUE, group = "type")
  expect_equal(cm2["hb:10001", "mc:20001"], 0)
  # group=TRUE means the default group
  expect_equal(quietly(
    cf_cosine_plot(q, partners = "outputs", threshold = 1, group = TRUE,
                   mapping = test_mapping(), labRow = q, matrix = TRUE)), cm)

  expect_error(cf_cosine_plot(mct, mapping = test_mapping()),
               "pass it to `multi_connection_table`")
})

test_that("multihop connectivity can use shared labels", {
  local_test_partners()
  mct <- quietly(multi_connection_table(q, "outputs", nhops = 1, min_frac = 0,
                                        mapping = test_mapping()))
  # Y1 is reached in hemibrain via 10014, which has no label
  expect_setequal(paste(mct$dataset, mct$shared_label),
                  c("hemibrain X1", "hemibrain Y1", "malecns X1", "malecns Y1"))
  expect_equal(mct$weight, rep(1, 4))
  cm <- quietly(cf_cosine_plot(q, partners = "outputs", threshold = 1, nhops = 1,
                               min_frac = 0, mapping = test_mapping(),
                               labRow = q, matrix = TRUE))
  expect_equal(cm["hb:10001", "mc:20001"], 1)

  expect_error(
    multi_connection_table(q, "outputs", nhops = 1,
                           mapping = subset(test_mapping(), dataset == "hemibrain")),
    "no labels for: malecns")
})

test_that("cf_partner_summary groups by shared label", {
  local_test_partners()
  local_mocked_bindings(cf_meta = function(ids, ...) {
    df <- keys2df(ids)
    df$key <- keys(df)
    df$type <- c(hemibrain = "Qh", malecns = "Qm")[df$dataset]
    df$class <- "central"
    df
  })
  s <- cf_partner_summary(q, partners = "outputs", mapping = test_mapping())
  # 10014 has no label
  expect_equal(nrow(s), 6L)
  expect_equal(unique(s$query), c("mc:Q", "hb:Q"))
  mcs <- s[s$dataset == "malecns", ]
  expect_equal(mcs$shared_label.post, c("A1", "B1,B2"))
  expect_equal(mcs$weight, c(20, 10))
  expect_equal(mcs$npost, 1:2)

  # weights are a fraction of all 25 synapses including those with 10014
  s <- cf_partner_summary(q, partners = "outputs", mapping = test_mapping(),
                          normalise = TRUE)
  expect_equal(sum(s$weight[s$dataset == "hemibrain"]), 22/25)
  expect_equal(sum(s$weight[s$dataset == "malecns"]), 1)

  m <- cf_partner_summary(q, partners = "outputs", mapping = test_mapping(),
                          rval = "matrix")
  expect_equal(m[c("hb:Q", "mc:Q"), c("A1", "B1,B2", "C1")],
               rbind("hb:Q" = c(10, 5, 5), "mc:Q" = c(20, 10, 0)),
               ignore_attr = TRUE)

  # query neurons without a label are kept
  nolabel <- subset(test_mapping(), id != 10001)
  s <- cf_partner_summary(q, partners = "outputs", mapping = nolabel)
  expect_equal(nrow(s), 6L)
  expect_true(all(is.na(s$shared_label.pre[s$dataset == "hemibrain"])))

  # other groups are not affected
  expect_equal(cf_partner_summary(q, partners = "outputs", group = "type",
                                  mapping = test_mapping()),
               cf_partner_summary(q, partners = "outputs"))
})

test_that("hemibrain_malecns_mapping is a valid mapping", {
  m <- prepare_mapping(hemibrain_malecns_mapping)
  # nothing was dropped e.g. because of missing labels or duplicate neurons
  expect_equal(nrow(m), nrow(hemibrain_malecns_mapping))
  expect_silent(check_mapping(m, c("hemibrain", "malecns")))
  # every label is in both datasets
  expect_true(all(count_label_datasets(
    m$shared_label, m, c("hemibrain", "malecns")) == 2L))
})
