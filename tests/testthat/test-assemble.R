################################################################################
# Unit tests for Spark-enabled feature assembly.
# Primary files: R/spark.R

################################################################################
testthat::test_that("assemble_xgb_features", {
  df_input <- readRDS(testthat::test_path(
    "..",
    "testdata",
    "assemble",
    "df_edge_cases.rds"
  ))
  list_args <- readRDS(testthat::test_path(
    "..",
    "testdata",
    "assemble",
    "list_assemble_args.rds"
  ))
  chr_test_dir <- withr::local_tempdir(
    pattern = "spark-assemble-",
    tmpdir = normalizePath(testthat::test_path(".."), mustWork = TRUE)
  )
  config <- sparklyr::spark_config()
  config[["spark.cores.max"]] <- "2"
  config[["spark.executor.cores"]] <- "1"
  config[["spark.executor.memory"]] <- "1g"
  config[["spark.sql.shuffle.partitions"]] <- "2"
  config[["spark.sql.warehouse.dir"]] <- paste0(
    "file:",
    file.path(chr_test_dir, "warehouse")
  )
  sc <- sparklyr::spark_connect(
    master = chr_test_master,
    spark_home = chr_test_home,
    config = config
  )
  withr::defer(sparklyr::spark_disconnect(sc))
  sparklyr::sdf_copy_to(
    sc,
    df_input,
    name = "assembler_input",
    overwrite = TRUE
  )

  tbl_labeled <- beethoven:::assemble_xgb_features(
    sc = sc,
    chr_feat_merge_sptmpl = "assembler_input",
    chr_feat_merge_xvar = list_args$chr_feat_merge_xvar,
    yvar = list_args$yvar,
    config = list_args$config
  )
  # Inspect the actual vector representation without converting sparse to dense.
  sprk_labeled <- sparklyr::spark_dataframe(tbl_labeled)
  sprk_labeled_vector <- sparklyr::invoke_static(
    sc,
    "org.apache.spark.sql.functions",
    "unwrap_udt",
    sparklyr::invoke(sprk_labeled, "col", "features")
  )
  sparklyr::sdf_register(
    sparklyr::invoke(
      sprk_labeled,
      "withColumn",
      "feature_vector",
      sprk_labeled_vector
    ),
    name = "assembled_labeled"
  )
  df_labeled <- DBI::dbGetQuery(
    sc,
    paste(
      "SELECT site_id, time, lon, lat, label,",
      "feature_vector.type AS vector_type,",
      "size(feature_vector.values) AS feature_count,",
      "feature_vector.values[0] AS feature_1,",
      "feature_vector.values[1] AS feature_2,",
      "feature_vector.values[2] AS feature_3,",
      "isnan(feature_vector.values[0]) AS temp_is_nan,",
      "isnan(feature_vector.values[1]) AS humid_is_nan",
      "FROM assembled_labeled ORDER BY time"
    )
  )

  # Return a Spark table that remains available for downstream fitting.
  testthat::expect_s3_class(tbl_labeled, "tbl_spark")
  # Keep identifiers, the aliased response, and the assembled features.
  testthat::expect_identical(
    colnames(tbl_labeled),
    c(
      "site_id",
      "time",
      "lon",
      "lat",
      "label",
      "features"
    )
  )
  # Retain every row, including rows with missing predictors.
  testthat::expect_equal(nrow(df_labeled), 8L)
  # Return dense vectors for every row, including the all-zero row.
  testthat::expect_true(all(df_labeled$vector_type == 1L))
  # Keep all three vector positions even when their values are zero.
  testthat::expect_true(all(df_labeled$feature_count == 3L))
  # Preserve site identifiers through assembly.
  testthat::expect_identical(df_labeled$site_id, df_input$site_id)
  # Preserve each hourly timestamp independently of display timezone.
  testthat::expect_identical(
    as.numeric(df_labeled$time),
    as.numeric(df_input$time)
  )
  # Preserve longitude values.
  testthat::expect_equal(df_labeled$lon, df_input$lon)
  # Preserve latitude values.
  testthat::expect_equal(df_labeled$lat, df_input$lat)
  # Alias the original response to label without changing its values.
  testthat::expect_equal(df_labeled$label, df_input$Sample_Measurement)
  # Keep temperature in the first position, including zeros and negatives.
  testthat::expect_equal(
    df_labeled$feature_1[c(1:4, 6:7)],
    df_input$temp[c(1:4, 6:7)]
  )
  # Keep observed humidity values in the second position.
  testthat::expect_equal(
    df_labeled$feature_2[-6],
    df_input$humid[-6]
  )
  # Keep binary smoke values in the third position.
  testthat::expect_equal(df_labeled$feature_3, as.numeric(df_input$smoke))
  # Convert an NA temperature to NaN in the feature vector.
  testthat::expect_true(df_labeled$temp_is_nan[5])
  # Convert an NA humidity value to NaN in the feature vector.
  testthat::expect_true(df_labeled$humid_is_nan[6])
  # Preserve an existing NaN temperature.
  testthat::expect_true(df_labeled$temp_is_nan[8])

  df_unlabeled_input <- readRDS(testthat::test_path(
    "..",
    "testdata",
    "assemble",
    "df_unlabeled.rds"
  ))
  sparklyr::sdf_copy_to(
    sc,
    df_unlabeled_input,
    name = "assembler_unlabeled",
    overwrite = TRUE
  )
  tbl_unlabeled <- beethoven:::assemble_xgb_features(
    sc = sc,
    chr_feat_merge_sptmpl = "assembler_unlabeled",
    chr_feat_merge_xvar = c("smoke", "humid", "temp"),
    yvar = NULL,
    config = list_args$config
  )
  sprk_unlabeled <- sparklyr::spark_dataframe(tbl_unlabeled)
  sprk_unlabeled_vector <- sparklyr::invoke_static(
    sc,
    "org.apache.spark.sql.functions",
    "unwrap_udt",
    sparklyr::invoke(sprk_unlabeled, "col", "features")
  )
  sparklyr::sdf_register(
    sparklyr::invoke(
      sprk_unlabeled,
      "withColumn",
      "feature_vector",
      sprk_unlabeled_vector
    ),
    name = "assembled_unlabeled"
  )
  df_unlabeled <- DBI::dbGetQuery(
    sc,
    paste(
      "SELECT feature_vector.values[0] AS feature_1,",
      "feature_vector.values[1] AS feature_2,",
      "feature_vector.values[2] AS feature_3",
      "FROM assembled_unlabeled ORDER BY time"
    )
  )
  # Assemble prediction data without requiring or returning a response.
  testthat::expect_identical(
    colnames(tbl_unlabeled),
    c(
      "site_id",
      "time",
      "lon",
      "lat",
      "features"
    )
  )
  # Retain all rows when no response is requested.
  testthat::expect_equal(nrow(df_unlabeled), 8L)
  # Honor the requested order by placing smoke first.
  testthat::expect_equal(df_unlabeled$feature_1, as.numeric(df_input$smoke))
  # Keep humidity in the requested second position.
  testthat::expect_equal(df_unlabeled$feature_2[2], 50)
  # Place the negative temperature in the requested third position.
  testthat::expect_equal(df_unlabeled$feature_3[3], -5)

  tbl_limited <- beethoven:::assemble_xgb_features(
    sc = sc,
    chr_feat_merge_sptmpl = "assembler_input",
    chr_feat_merge_xvar = list_args$chr_feat_merge_xvar,
    yvar = list_args$yvar,
    config = list(int_maxrows = 3L)
  )
  # Apply a positive row limit without assuming which rows Spark selects.
  testthat::expect_equal(
    sparklyr::invoke(sparklyr::spark_dataframe(tbl_limited), "count"),
    3
  )
})

################################################################################
testthat::test_that("assemble_xgb_features failures", {
  df_input <- readRDS(testthat::test_path(
    "..",
    "testdata",
    "assemble",
    "df_edge_cases.rds"
  ))
  list_args <- readRDS(testthat::test_path(
    "..",
    "testdata",
    "assemble",
    "list_assemble_args.rds"
  ))
  chr_test_dir <- withr::local_tempdir(
    pattern = "spark-assemble-",
    tmpdir = normalizePath(testthat::test_path(".."), mustWork = TRUE)
  )
  config <- sparklyr::spark_config()
  config[["spark.cores.max"]] <- "2"
  config[["spark.executor.cores"]] <- "1"
  config[["spark.executor.memory"]] <- "1g"
  config[["spark.sql.shuffle.partitions"]] <- "2"
  config[["spark.sql.warehouse.dir"]] <- paste0(
    "file:",
    file.path(chr_test_dir, "warehouse")
  )
  sc <- sparklyr::spark_connect(
    master = chr_test_master,
    spark_home = chr_test_home,
    config = config
  )
  withr::defer(sparklyr::spark_disconnect(sc))
  sparklyr::sdf_copy_to(
    sc,
    df_input,
    name = "assembler_input",
    overwrite = TRUE
  )

  df_missing_lon <- readRDS(testthat::test_path(
    "..",
    "testdata",
    "assemble",
    "df_missing_lon.rds"
  ))
  sparklyr::sdf_copy_to(
    sc,
    df_missing_lon,
    name = "assembler_missing_lon",
    overwrite = TRUE
  )

  # Reject an unregistered input table.
  testthat::expect_error(
    beethoven:::assemble_xgb_features(
      sc = sc,
      chr_feat_merge_sptmpl = "missing_assembler_table",
      chr_feat_merge_xvar = list_args$chr_feat_merge_xvar,
      yvar = list_args$yvar,
      config = list_args$config
    ),
    regexp = "TABLE_OR_VIEW_NOT_FOUND"
  )

  # Reject a predictor column that is absent from the table.
  testthat::expect_error(
    beethoven:::assemble_xgb_features(
      sc = sc,
      chr_feat_merge_sptmpl = "assembler_input",
      chr_feat_merge_xvar = c("temp", "missing_feature", "smoke"),
      yvar = list_args$yvar,
      config = list_args$config
    ),
    regexp = "UNRESOLVED_COLUMN"
  )

  # Reject a response column that is absent from the table.
  testthat::expect_error(
    beethoven:::assemble_xgb_features(
      sc = sc,
      chr_feat_merge_sptmpl = "assembler_input",
      chr_feat_merge_xvar = list_args$chr_feat_merge_xvar,
      yvar = "missing_response",
      config = list_args$config
    ),
    regexp = "UNRESOLVED_COLUMN"
  )

  # Require the longitude identifier even when it is not a predictor.
  testthat::expect_error(
    beethoven:::assemble_xgb_features(
      sc = sc,
      chr_feat_merge_sptmpl = "assembler_missing_lon",
      chr_feat_merge_xvar = list_args$chr_feat_merge_xvar,
      yvar = list_args$yvar,
      config = list_args$config
    ),
    regexp = "UNRESOLVED_COLUMN"
  )

  # Reject a string column supplied as a numeric predictor.
  testthat::expect_error(
    beethoven:::assemble_xgb_features(
      sc = sc,
      chr_feat_merge_sptmpl = "assembler_input",
      chr_feat_merge_xvar = c("site_id", "humid", "smoke"),
      yvar = list_args$yvar,
      config = list_args$config
    ),
    regexp = "Data type string.*not supported"
  )
})

################################################################################
