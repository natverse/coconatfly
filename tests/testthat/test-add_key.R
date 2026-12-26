# selection copied from bigclust-web, including some awkward quoting
bcsel <- paste(
  "id\tlabel\tdataset\tcn_frac_used\tsource\tmapping\tside",
  "720575940620309876\tCB1935\tFlyWire\t0.63\tprecomputed://https://x.org/783_v2/\t\tleft",
  "720575940622846090\tCB2078\tFlyWire\t0.77\tprecomputed://https://x.org/783_v2/\tCB2078\tleft",
  "54024\t\"5\"\"HT, odd's #1\"\tMaleCNS\t0.38\tprecomputed://gs://flyem-male-cns/v0.9/segmentation\tCB2078\tleft",
  "387878711\tSLP096\tHemibrain\t0.56\tprecomputed://https://x.org/hemibrain2mcns/\t\tright",
  "387878711\tSLP096\tHemibrain\t0.56\tprecomputed://https://x.org/hemibrain2mcns/\t\t",
  "", sep = "\n")
bckeys <- c("fw:720575940620309876", "fw:720575940622846090", "mc:54024",
            "hb:387878711", "hb:387878711")
bcids <- list(flywire = c("720575940620309876", "720575940622846090"),
              hemibrain = "387878711", malecns = "54024")

test_that("cf_add_key works for bigclust text", {
  df <- cf_add_key(bcsel)
  expect_equal(df$key, bckeys)
  # original columns are untouched
  expect_equal(df$dataset[1], "FlyWire")
  expect_equal(df$label[3], "5\"HT, odd's #1")
  expect_true(is.na(df$mapping[1]))
  # one element per line, as returned by clipr::read_clip()
  expect_equal(cf_add_key(strsplit(bcsel, "\n")[[1]]), df)
  # existing keys are left alone
  expect_equal(cf_add_key(df), df)
  expect_equal(cf_add_key(df["key"]), df["key"])
  # csv
  expect_equal(cf_add_key("bodyId,dataset\n54024,mcns")$key, "mc:54024")
})

test_that("cf_add_key finds id and dataset columns", {
  for(col in c("id", "bodyId", "bodyid", "root_id", "pt_root_id", "root_783",
               "Segment ID")) {
    df <- stats::setNames(data.frame("12345", "hemibrain"), c(col, "Dataset"))
    expect_equal(cf_add_key(df)$key, "hb:12345", info = col)
  }
  # CAVE tables have an annotation id as well as a root id
  df <- data.frame(id = 1:2, pt_root_id = c("12345", "12346"))
  expect_error(cf_add_key(df, datasets = "banc"), "More than one.*idcol")
  expect_equal(cf_add_key(df, idcol = "pt_root_id", datasets = "banc")$key,
               c("bc:12345", "bc:12346"))
  expect_error(cf_add_key(data.frame(a = 1)), "Unable to find.*idcol")
  expect_error(cf_add_key(data.frame(id = 12345)), "Unable to find.*datasetcol")
  expect_error(cf_add_key(df, idcol = "rhubarb"), "no column")

  # partner style tables
  df <- data.frame(pre_id = "12345", post_id = "12346", dataset = "manc")
  df <- cf_add_key(df, idcol = "pre_id", keycol = "pre_key")
  df <- cf_add_key(df, idcol = "post_id", keycol = "post_key")
  expect_equal(c(df$pre_key, df$post_key), c("mv:12345", "mv:12346"))
})

test_that("dataset names are standardised", {
  expect_equal(
    standardise_datasets(c("FlyWire", "FAFB", "flywire_783", "fw", "male-cns:v0.9",
                           "Male CNS", "mcns", NA, "hemibrain:v1.2.1", "manc v1.2.1",
                           "optic-lobe:v1.1", "BANC", "")),
    c("flywire", "flywire", "flywire", "flywire", "malecns", "malecns", "malecns",
      NA, "hemibrain", "manc", "opticlobe", "banc", NA))
  expect_error(standardise_datasets("Mars"), "Unknown dataset")

  register_rhubarb()
  expect_equal(standardise_datasets(c("rb", "Rhubarb")), c("rhubarb", "rhubarb"))

  df <- data.frame(id = c(12345, 12346), dataset = c("Left", "FlyWire"))
  expect_equal(cf_add_key(df, datasets = c(Left = "hemibrain"))$key,
               c("hb:12345", "fw:12346"))
  expect_error(cf_add_key(df, datasets = c("flywire", "hemibrain")), "named vector")
})

test_that("cf_add_key handles missing and bad ids", {
  df <- data.frame(id = c("12345", NA, "12346"), dataset = c("manc", "manc", NA))
  expect_equal(cf_add_key(df)$key, c("mv:12345", NA, NA))
  expect_equal(meta2cfids(df)$manc, "12345")
  expect_error(meta2cfids(df[2:3, ]), "No neurons")

  expect_error(cf_add_key("id\tdataset\nabc\tMaleCNS"), "Invalid ids")
  expect_error(cf_add_key(data.frame(id = 720575940620309876, dataset = "fw")),
               "precision")
  id64 <- bit64::as.integer64("720575940620309876")
  expect_equal(cf_add_key(data.frame(id = id64, dataset = "fw"))$key, bckeys[1])
  expect_error(cf_add_key(data.frame(id = 1, dataset = "fw", key = "a")), "keycol")
  expect_error(cf_add_key(""), "separated text")
})

test_that("meta2cfids returns ids", {
  ids <- meta2cfids(bcsel)
  expect_s3_class(ids, "cidlist")
  expect_equal(unclass(ids), bcids, ignore_attr = "expanded")
  expect_silent(check_expanded(ids))
  expect_setequal(keys(ids), bckeys)
  # IDs rather than Meta Data copied from bigclust
  expect_error(meta2cfids("54024\n71099"), "Unable to find")
})

test_that("meta2cfids returns a parseable call", {
  cl <- parse(text = meta2cfids(bcsel, rval = "call"))[[1]]
  expect_equal(cl[[1]], quote(cf_ids))
  expect_equal(lapply(as.list(cl)[-1], eval), bcids)

  # long id vectors are wrapped but still intact
  code <- meta2cfids(data.frame(id = 10001:10100), datasets = "mc", rval = "call")
  expect_true(all(nchar(strsplit(code, "\n")[[1]]) <= 80))
  expect_equal(eval(parse(text = code)[[1]]$malecns), as.character(10001:10100))
})

test_that("malformed text is an error rather than giving the wrong neurons", {
  # trailing delimiter in rows but not header, which would shift columns
  expect_error(cf_add_key("id\tpost\tdataset\n54024\t99999\tmcns\t"), "Unable to parse")
  # unquoted separator in a late row, which would wrap onto an extra row
  txt <- c("id,label", paste0(10001:10007, ",a"), "10008,a,55555")
  expect_error(cf_add_key(txt, datasets = "manc"), "Unable to parse.*9")
  # stray quotes, which would swallow rows
  expect_error(
    cf_add_key("id\tlabel\tdataset\n54024\t5\"HT\tmcns\n54025\tb\"\tmcns"),
    "Unable to parse")
  expect_error(cf_add_key("id\tlabel\tdataset\n54024\t\"odd\tmcns\n54025\tb\tmcns"),
               "Unable to parse")
  # but short rows are fine
  expect_equal(cf_add_key("id\tdataset\tside\n54024\tmcns")$key, "mc:54024")
})

test_that("an empty key column is filled in", {
  expect_equal(cf_add_key("id\tdataset\tkey\n54024\tmcns\t")$key, "mc:54024")
  expect_equal(meta2cfids("id\tdataset\tkey\n54024\tmcns\t")$malecns, "54024")
})

test_that("ids that could not be used in keys are rejected", {
  expect_error(cf_add_key(data.frame(id = 1234, dataset = "mc")), "Invalid ids: 1234")
  expect_error(cf_add_key(data.frame(id = 12345.6, dataset = "mc")), "whole numbers")
  expect_equal(cf_add_key(data.frame(id = c(1e5, NA), dataset = "mc"))$key,
               c("mc:100000", NA))
})

test_that("dataset translation is flexible but not too flexible", {
  # same names accepted for translations as elsewhere, ignoring case
  expect_equal(standardise_datasets(c("Male", "Female"), c(male = "mc", Female = "FAFB")),
               c("malecns", "flywire"))
  # user translation wins even for known datasets
  expect_equal(standardise_datasets("mc", c(MC = "hemibrain")), "hemibrain")
  # partial matches could silently pick the wrong dataset
  for(d in c("b", "fly", "hemi", "Male"))
    expect_error(standardise_datasets(d), "Unknown dataset.*datasets", info = d)
  expect_equal(standardise_datasets("Male", c(Male = "manc")), "manc")
})

test_that("missing keys are filled in", {
  df <- data.frame(id = c("12345", "12346", NA), dataset = "manc",
                   key = c("hb:99999", NA, NA))
  # existing keys are not changed
  expect_equal(cf_add_key(df)$key, c("hb:99999", "mv:12346", NA))
  expect_equal(unclass(meta2cfids(df)), list(hemibrain = "99999", manc = "12346"),
               ignore_attr = "expanded")
  # nothing to fill them with
  expect_equal(cf_add_key(df["key"]), df["key"])
  expect_equal(cf_add_key(df[c("id", "key")]), df[c("id", "key")])
  # specifying a column replaces everything
  expect_equal(cf_add_key(df, idcol = "id")$key, c("mv:12345", "mv:12346", NA))
})

test_that("id 0 is treated as missing", {
  for(ids in list(c("0", "12345"), c(0, 12345), bit64::as.integer64(c(0, 12345)))) {
    df <- data.frame(id = ids, dataset = "manc")
    expect_equal(cf_add_key(df)$key, c(NA, "mv:12345"))
    expect_equal(meta2cfids(df)$manc, "12345")
  }
  expect_equal(meta2cfids(data.frame(key = c("mv:0", "mv:12345")))$manc, "12345")
})

test_that("calls quote non-syntactic dataset names", {
  cl <- parse(text = cf_ids_call(list(`foo-baz` = "54024")))[[1]]
  expect_equal(names(cl)[2], "foo-baz")
})

test_that("registered datasets with a digit in their names work", {
  # an unregistered numbered variant must not be treated as a version of flywire
  expect_error(standardise_datasets("flywire_2"), "Unknown dataset")
  expect_equal(standardise_datasets(c("manc 1.2.1", "flywire_v783")),
               c("manc", "flywire"))

  coconat::register_dataset('rhubarb2', shortname = 'r2', sex = 'U',
                            species = 'Rheum rhabarbarum', age = 'adult',
                            namespace = 'coconatfly')
  withr::defer(rm("rhubarb2", envir = coconat:::dataset_namespace('coconatfly')))
  expect_equal(standardise_datasets("Rhubarb_2"), "rhubarb2")
  ids <- meta2cfids(data.frame(id = c(12345, 12346), dataset = c("rhubarb2", "fw")))
  expect_equal(unclass(ids), list(flywire = "12346", rhubarb2 = "12345"),
               ignore_attr = "expanded")
})
