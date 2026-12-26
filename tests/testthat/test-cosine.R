test_that("cosine plots work", {
  expect_s3_class(
    cf_cosine_plot(cf_ids(hemibrain="/type:LAL00.+"), group = F, heatmap = F),
    'hclust')

  expect_true(
    is.matrix(cf_cosine_plot(
      cf_ids(hemibrain="/type:LAL00.+"), group = F, heatmap = F, matrix = T)))

  lalmeta=cf_meta(cf_ids(hemibrain="/type:LAL00.+"))
  # NB left_join requires the id columns to have the same character data type
  mytypes=data.frame(
    id=as.character(c(5813047453, 1011611587)),
    mytype=c("alice", 'bob'))
  lalmeta2=dplyr::left_join(lalmeta, mytypes, by='id') %>%
    mutate(label=glue::glue('{type}_{side} :: {mytype}'))

  expect_type(
    dend <- lalmeta2 %>% with(cf_cosine_plot(key, labRow=label, heatmap = T)),
    'list')
  expect_error(cf_cosine_plot(cf_ids(hemibrain="/type:LAL00.+"), letters[1:15]))
  op <- options(fafbseg.use_static_celltypes=T)
  on.exit(options(op))
  nofw=inherits(try(dna02.fw <- cf_ids(flywire = 'DNa02', expand = T), silent = TRUE), "try-error")
  skip_if(nofw, message = 'No flywire annotations available.')

  lalids=cf_ids(hemibrain="/type:LAL(00.+|044)", flywire = "/type:LAL00.+")
  suppressWarnings(suppressMessages(hc <- cf_cosine_plot(lalids, heatmap = F)))
  suppressWarnings(suppressMessages(expect_message(hc1 <- cf_cosine_plot(lalids, min_datasets = -1, heatmap = F),
                 "Keeping .*connections")))
  suppressWarnings(
    suppressMessages(
      expect_equal(cf_cosine_plot(lalids, min_datasets = 1, heatmap = F),
                   hc1)))
})


test_that("cosine plot with no partners", {
  op <- options(fafbseg.use_static_celltypes=T)
  on.exit(options(op))

  suppressWarnings(
    suppressMessages(
      expect_warning(cf_cosine_plot(cf_ids(hemibrain = 'ORN_DA1', flywire = 'ORN_DA1'), threshold = 8),
                     "no inputs.*flywire")
    ))
})


test_that("cosine plot with v2 flywire data", {
  skip_if(inherits(register_flywire2(), 'try-error'))
  op <- options(fafbseg.use_static_celltypes=T)
  on.exit(options(op))
  cf_cosine_plot(cf_ids('/type:LAL0(08|09|10|42)', datasets = c("hemibrain", "fx")))
})

test_that("drop_query_partners drops connections between query neurons", {
  # q1 and q2 connect to each other as well as to other neurons. fw:10003 has the
  # same type as the query neurons but is not one of them, so it must be kept
  edges <- data.frame(
    pre_key  = c("fw:10001", "fw:10001", "fw:10001", "fw:10002", "fw:10002",
                 "fw:10011", "fw:10012"),
    post_key = c("fw:10002", "fw:10011", "fw:10003", "fw:10001", "fw:10012",
                 "fw:10001", "fw:10002"),
    weight   = c(20, 10, 5, 8, 6, 7, 9))
  types <- c("fw:10001"="Q", "fw:10002"="Q", "fw:10003"="Q", "fw:10011"="A",
             "fw:10012"="B")
  mock_partners <- function(ids, threshold=1L, partners="outputs", ...) {
    outputs <- partners=="outputs"
    e <- edges[edges[[if(outputs) "pre_key" else "post_key"]] %in% ids, ]
    e$type <- unname(types[e[[if(outputs) "post_key" else "pre_key"]]])
    e$dataset <- "flywire"
    e
  }
  testthat::local_mocked_bindings(cf_partners = mock_partners)
  q <- c("fw:10001", "fw:10002")

  # the default keeps every connection
  all <- multi_connection_table(q, partners=c("inputs", "outputs"))
  expect_equal(nrow(all), 9L)

  mct <- multi_connection_table(q, partners=c("inputs", "outputs"),
                                drop_query_partners=TRUE)
  partner <- ifelse(mct$partners=="inputs", mct$pre_key, mct$post_key)
  expect_setequal(partner[mct$partners=="inputs"], c("fw:10011", "fw:10012"))
  expect_setequal(partner[mct$partners=="outputs"],
                  c("fw:10011", "fw:10012", "fw:10003"))
  # nothing else is lost
  keep <- !ifelse(all$partners=="inputs", all$pre_key, all$post_key) %in% q
  expect_equal(mct, all[keep, ])

  # and in one direction
  out <- multi_connection_table(q, partners="outputs", drop_query_partners=TRUE)
  expect_equal(out$post_key, c("fw:10011", "fw:10003", "fw:10012"))
  # query neurons connected only to each other are reported as dropped
  edges <- edges[edges$pre_key=="fw:10001" | edges$post_key=="fw:10001", ]
  expect_warning(
    multi_connection_table(q, partners="outputs", drop_query_partners=TRUE),
    "Dropping 1 key")
})
